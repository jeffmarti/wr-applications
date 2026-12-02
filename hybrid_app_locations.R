# =============================================================================
# hybrid_app_locations.R
#
# Builds ONE point per water right application, choosing between:
#   "PLSS TRS"     - section centroid from the WRTS TRS, which is the
#                    POINT OF DIVERSION / WITHDRAWAL
#   "Ecology POU"  - a point inside Ecology's mapped place-of-use polygon(s)
#                    from MapServer layer 197
#
# DECISION RULE (thresholds set in SETTINGS)
#   The map represents the point of diversion/withdrawal. A POU point is
#   used only when it is a MORE PRECISE stand-in for that location:
#
#   Has POU + TRS:
#     POU polygon <= max_pou_acres  AND  TRS point within max_trs_dist_mi
#       of the polygon                         -> Ecology POU (more precise)
#     POU polygon >  max_pou_acres             -> PLSS TRS (large service
#       area, e.g. municipal / irrigation district)
#     TRS point  >  max_trs_dist_mi from POU   -> PLSS TRS (diversion is
#       away from the place of use, e.g. river pumps, trust water)
#   POU only (TRS geocoding failed)            -> Ecology POU (rescue)
#   TRS only (not mapped by Ecology)           -> PLSS TRS
#
#   The loc_reason column records which rule applied to each application.
#
# INPUT : data/applications.rds  (the file the app reads; refreshed weekly by
#         GitHub Actions). $records + $unmapped are both used, so an Ecology
#         polygon can rescue applications whose TRS could not be geocoded.
#         Run from the project root (open wr-applications.Rproj first),
#         and do a Git Pull first so applications.rds is current.
#
# OUTPUT (written to the output folder set below):
#   hybrid_app_points.csv        - every located application, with lon/lat,
#                                  loc_source and loc_reason
#   hybrid_app_points.gpkg       - GIS layers for QGIS:
#                                    hybrid_points  (the chosen points)
#                                    trs_points     (all TRS centroids)
#                                    pou_polygons   (Ecology POU polygons)
#   trs_vs_pou_discrepancies.csv - applications where the TRS point is far
#                                  from Ecology's polygon (worth a look)
#
# PARTS
#   PART 1  Read your TRS points from data/applications.rds
#   PART 2  Download Ecology POU polygons from layer 197 (by WR_DOC_ID)
#   PART 3  One point per application inside its polygon(s)
#   PART 4  Compare TRS vs POU for every application that has both
#   PART 5  Apply the decision rule and build the hybrid layer
#   PART 6  Summaries (coverage, decisions, validation)
#   PART 7  Write outputs
#
# Packages: httr2, jsonlite, dplyr, sf
#   install.packages(c("httr2", "jsonlite", "dplyr", "sf"))
# =============================================================================

library(httr2)
library(jsonlite)
library(dplyr)
library(sf)


# =============================================================================
# SETTINGS  <-- edit these if needed
# =============================================================================

# The app's data file (built by pipeline/prepare_app_data.R)
app_rds <- "data/applications.rds"

# Where to write results
out_dir <- "output"

# Decision rule thresholds
max_pou_acres   <- 640   # one section; larger POUs fall back to the TRS point
max_trs_dist_mi <- 1     # TRS point must be within this distance of the POU
                         # polygon (a section centroid can be up to ~0.7 mi
                         # from anything in its section, so 1 mi allows slack)

# Distance (miles) beyond which an application is listed in the
# discrepancy file for review
flag_miles <- 2

# Ecology's Water Resources Map Service moves between TWO addresses; only one
# is live at a time. The place-of-use layer is found by name at whichever
# answers (it was layer 197 at the first address on 12/2/2026). The same
# logic is used by pipeline/hybrid_locations.R.
pou_services <- c(
  "https://gis.ecology.wa.gov/serverext/rest/services/WR/Ecology_Water_Resources_Map_Service/MapServer",
  "https://gis.ecology.wa.gov/serverext/rest/services/WR/Water_Resources_Map_Service/MapServer"
)
pou_layer_name <- "All_POUs_Active_Joined_ProductionVersion"
pou_layer_id   <- 197   # fallback if the name isn't found

# Ecology's server returns 403 for R's default user-agent
browser_ua <- paste(
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36",
  "(KHTML, like Gecko) Chrome/131.0 Safari/537.36"
)

# Find the place-of-use layer at whichever service address answers
get_json <- function(url) {
  resp <- request(url) |> req_url_query(f = "json") |>
    req_user_agent(browser_ua) |> req_timeout(60) |>
    req_error(is_error = function(resp) FALSE) |> req_perform()
  if (resp_status(resp) != 200) stop("HTTP ", resp_status(resp))
  parsed <- fromJSON(resp_body_string(resp), simplifyVector = FALSE)
  if (!is.null(parsed$error)) stop("ArcGIS error ", parsed$error$code, ": ", parsed$error$message)
  parsed
}
find_pou_layer <- function() {
  for (svc in pou_services) {
    url <- tryCatch({
      layers <- get_json(svc)$layers
      nms <- vapply(layers, function(l) as.character(l$name), character(1))
      ids <- vapply(layers, function(l) as.integer(l$id), integer(1))
      id  <- if (pou_layer_name %in% nms) ids[match(pou_layer_name, nms)] else pou_layer_id
      paste0(svc, "/", id)
    }, error = function(e) { cat("  ", svc, "- not usable:", conditionMessage(e), "\n"); NULL })
    if (!is.null(url)) return(url)
  }
  stop("Place-of-use layer not found at either map service address.")
}
pou_layer_url <- find_pou_layer()
query_url     <- paste0(pou_layer_url, "/query")
cat("Place-of-use layer        :", pou_layer_url, "\n")

# Equal-area projection in meters (CONUS Albers) for areas and distances
work_crs <- 5070
m_per_mi <- 1609.344

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


# =============================================================================
# PART 1: Read your TRS points from the app's data file
#
# Uses the ORIGINAL lon/lat (the TRS centroid), not lon_sprd/lat_sprd (the
# small ring offsets the app adds so stacked points can be clicked).
# =============================================================================
if (!file.exists(app_rds)) {
  stop("Can't find ", app_rds, ". Open wr-applications.Rproj so the working ",
       "directory is the project root, then try again.")
}

app_data <- readRDS(app_rds)
cat("App data current as of    :", format(app_data$info$data_date, "%m/%d/%Y"), "\n")

trs_raw <- bind_rows(app_data$records, app_data$unmapped) |>
  select(-any_of(c("lon_sprd", "lat_sprd", "n_stack"))) |>
  rename(WR_DOC_ID = wr_doc_id,
         trs_lon   = lon,
         trs_lat   = lat) |>
  mutate(WR_DOC_ID = as.integer(WR_DOC_ID)) |>
  filter(!is.na(WR_DOC_ID))

# Safety check: WR_DOC_ID should be unique
n_dupes <- sum(duplicated(trs_raw$WR_DOC_ID))
if (n_dupes > 0) {
  warning(n_dupes, " duplicate WR_DOC_ID rows; keeping the first of each.")
  trs_raw <- distinct(trs_raw, WR_DOC_ID, .keep_all = TRUE)
}

all_ids <- unique(trs_raw$WR_DOC_ID)

# TRS points as sf (only rows that have coordinates)
trs_pts <- trs_raw |>
  filter(!is.na(trs_lon), !is.na(trs_lat)) |>
  select(WR_DOC_ID, trs_lon, trs_lat) |>
  st_as_sf(coords = c("trs_lon", "trs_lat"), crs = 4326, remove = FALSE) |>
  st_transform(work_crs)

cat("Applications in app data  :", length(all_ids), "\n")
cat("  with TRS coordinates    :", nrow(trs_pts), "\n")


# =============================================================================
# PART 2: Download Ecology POU polygons from layer 197, by WR_DOC_ID
#
# Asks for 200 documents per request (about 1 MB of GeoJSON each), so
# ~4,000 applications takes ~20 requests.
# =============================================================================
get_pou_chunk <- function(ids) {
  resp <- request(query_url) |>
    req_url_query(
      where             = paste0("WR_DOC_ID IN (", paste(ids, collapse = ","), ")"),
      outFields         = "WR_DOC_ID,WR_Doc_NR,WaRecPhaseTypeCode,WR_Doc_Type_CD",
      returnGeometry    = "true",
      outSR             = 4326,
      geometryPrecision = 6,
      f                 = "geojson"
    ) |>
    req_user_agent(browser_ua) |>
    req_retry(max_tries = 3) |>
    req_error(is_error = function(resp) FALSE) |>
    req_perform()

  if (resp_status(resp) != 200) {
    stop("HTTP ", resp_status(resp), ":\n", substr(resp_body_string(resp), 1, 500))
  }

  txt    <- resp_body_string(resp)
  parsed <- fromJSON(txt, simplifyVector = FALSE)

  if (!is.null(parsed$error)) stop("ArcGIS error: ", parsed$error$message)
  if (length(parsed$features) == 0) return(NULL)        # none mapped
  if (length(parsed$features) >= 2000) {
    warning("A chunk returned 2000+ polygons; some may be missing. Reduce chunk size.")
  }

  st_read(txt, quiet = TRUE)
}

chunk_size <- 200
id_chunks  <- split(all_ids, ceiling(seq_along(all_ids) / chunk_size))

pou_list <- vector("list", length(id_chunks))
for (i in seq_along(id_chunks)) {
  pou_list[[i]] <- get_pou_chunk(id_chunks[[i]])
  cat("POU request", i, "of", length(id_chunks), "\r")
}
cat("\n")

pou_raw <- do.call(rbind, Filter(Negate(is.null), pou_list))
cat("POU polygons downloaded   :", nrow(pou_raw), "\n")


# =============================================================================
# PART 3: One point per application, guaranteed inside its polygon(s)
# =============================================================================
pou_doc <- pou_raw |>
  mutate(WR_DOC_ID = as.integer(WR_DOC_ID)) |>
  st_zm() |>                              # layer has Z values; drop them
  st_transform(work_crs) |>
  st_make_valid() |>
  filter(!st_is_empty(geometry)) |>
  group_by(WR_DOC_ID) |>
  summarise(
    n_polygons = n(),
    geometry   = st_union(geometry),       # merge multi-parcel POUs
    .groups    = "drop"
  ) |>
  mutate(area_acres = round(as.numeric(st_area(geometry)) / 4046.856, 1))

# st_point_on_surface() always lands inside the shape (a true centroid
# can fall outside an irregular or multi-part polygon)
pou_pts <- suppressWarnings(st_point_on_surface(pou_doc))

cat("Applications with POU     :", nrow(pou_pts), "\n")


# =============================================================================
# PART 4: Compare TRS vs POU for every application that has both
# =============================================================================
both_ids <- intersect(pou_doc$WR_DOC_ID, trs_pts$WR_DOC_ID)

# Line up the three layers in the same WR_DOC_ID order
poly_m <- pou_doc[match(both_ids, pou_doc$WR_DOC_ID), ]
popt_m <- pou_pts[match(both_ids, pou_pts$WR_DOC_ID), ]
trs_m  <- trs_pts[match(both_ids, trs_pts$WR_DOC_ID), ]

validation <- tibble(
  WR_DOC_ID       = both_ids,
  # 0 means the TRS point falls inside the Ecology polygon
  trs_to_poly_mi  = as.numeric(st_distance(trs_m, poly_m, by_element = TRUE)) / m_per_mi,
  trs_to_point_mi = as.numeric(st_distance(trs_m, popt_m, by_element = TRUE)) / m_per_mi
) |>
  mutate(across(c(trs_to_poly_mi, trs_to_point_mi), \(x) round(x, 2)))


# =============================================================================
# PART 5: Apply the decision rule and build the hybrid layer
# =============================================================================
reason_levels <- c(
  "POU within size and distance limits",
  "POU larger than size limit - point of diversion used",
  "Point of diversion away from POU - point of diversion used",
  "Place of use - no TRS available",
  "Not mapped by Ecology - point of diversion used"
)

decisions <- tibble(WR_DOC_ID = all_ids) |>
  mutate(has_pou = WR_DOC_ID %in% pou_doc$WR_DOC_ID,
         has_trs = WR_DOC_ID %in% trs_pts$WR_DOC_ID) |>
  filter(has_pou | has_trs) |>
  left_join(st_drop_geometry(pou_doc), by = "WR_DOC_ID") |>
  left_join(validation, by = "WR_DOC_ID") |>
  mutate(
    loc_reason = case_when(
      has_pou & has_trs & area_acres > max_pou_acres       ~ reason_levels[2],
      has_pou & has_trs & trs_to_poly_mi > max_trs_dist_mi ~ reason_levels[3],
      has_pou & has_trs                                    ~ reason_levels[1],
      has_pou                                              ~ reason_levels[4],
      TRUE                                                 ~ reason_levels[5]
    ),
    loc_source = if_else(loc_reason %in% reason_levels[c(1, 4)],
                         "Ecology POU", "PLSS TRS")
  )

ids_pou <- decisions$WR_DOC_ID[decisions$loc_source == "Ecology POU"]
ids_trs <- decisions$WR_DOC_ID[decisions$loc_source == "PLSS TRS"]

hybrid <- rbind(
  pou_pts |> filter(WR_DOC_ID %in% ids_pou) |> select(WR_DOC_ID),
  trs_pts |> filter(WR_DOC_ID %in% ids_trs) |> select(WR_DOC_ID)
) |>
  st_transform(4326)

# Add lon/lat of the chosen point, the decision columns, and all your
# original attributes (trs_lon / trs_lat are kept for comparison)
coords <- st_coordinates(hybrid)
hybrid <- hybrid |>
  mutate(lon = round(coords[, 1], 6),
         lat = round(coords[, 2], 6)) |>
  left_join(select(decisions, WR_DOC_ID, loc_source, loc_reason,
                   n_polygons, area_acres, trs_to_poly_mi),
            by = "WR_DOC_ID") |>
  left_join(trs_raw, by = "WR_DOC_ID") |>
  relocate(WR_DOC_ID, loc_source, loc_reason, lon, lat)


# =============================================================================
# PART 6: Summaries
# =============================================================================

# ---- Coverage --------------------------------------------------------------
cat("\nHybrid located:", nrow(hybrid), "of", length(all_ids),
    sprintf("(%.1f%%)\n", 100 * nrow(hybrid) / length(all_ids)))

# ---- Decisions -------------------------------------------------------------
cat("\nDecision rule (POU <=", max_pou_acres, "ac and TRS within",
    max_trs_dist_mi, "mi):\n")
decisions |>
  mutate(loc_reason = factor(loc_reason, levels = reason_levels)) |>
  count(loc_source, loc_reason) |>
  mutate(pct = round(100 * n / sum(n), 1)) |>
  print(width = Inf)

cat("\nChosen source by application type:\n")
print(table(hybrid$app_type, hybrid$loc_source, useNA = "ifany"))

# Sanity check: every POU point used for an application with a TRS should
# be within max_trs_dist_mi of that TRS's polygon, by construction
n_bad <- sum(decisions$loc_reason == reason_levels[1] &
               decisions$trs_to_poly_mi > max_trs_dist_mi, na.rm = TRUE)
if (n_bad > 0) warning(n_bad, " POU points broke the distance rule - check PART 5.")

# ---- Validation: how close are TRS points to Ecology's polygons? -----------
cat("\nValidation on", nrow(validation), "applications with both locations:\n")
cat("  TRS point inside POU polygon    :",
    sprintf("%.1f%%", 100 * mean(validation$trs_to_poly_mi == 0)), "\n")
cat("  TRS point within", max_trs_dist_mi, "mi of polygon  :",
    sprintf("%.1f%%", 100 * mean(validation$trs_to_poly_mi <= max_trs_dist_mi)), "\n")
cat("  More than", flag_miles, "mi from polygon  :",
    sum(validation$trs_to_poly_mi > flag_miles), "applications\n")
cat("  Distance TRS point -> POU point (miles), quantiles:\n")
print(round(quantile(validation$trs_to_point_mi,
                     c(0.10, 0.25, 0.50, 0.75, 0.90, 0.99)), 2))

discrepancies <- validation |>
  filter(trs_to_poly_mi > flag_miles) |>
  left_join(select(decisions, WR_DOC_ID, n_polygons, area_acres,
                   loc_source, loc_reason), by = "WR_DOC_ID") |>
  left_join(select(trs_raw, -trs_lon, -trs_lat), by = "WR_DOC_ID") |>
  arrange(desc(trs_to_poly_mi))


# =============================================================================
# PART 7: Write outputs
# =============================================================================
write.csv(st_drop_geometry(hybrid),
          file.path(out_dir, "hybrid_app_points.csv"), row.names = FALSE)

gpkg <- file.path(out_dir, "hybrid_app_points.gpkg")

st_write(hybrid, gpkg, layer = "hybrid_points",
         delete_dsn = TRUE, quiet = TRUE)

st_write(trs_pts |> st_transform(4326) |>
           left_join(select(decisions, WR_DOC_ID, loc_source, loc_reason),
                     by = "WR_DOC_ID"),
         gpkg, layer = "trs_points", delete_layer = TRUE, quiet = TRUE)

st_write(pou_doc |> st_transform(4326) |>
           left_join(select(decisions, WR_DOC_ID, loc_source, loc_reason,
                            trs_to_poly_mi), by = "WR_DOC_ID"),
         gpkg, layer = "pou_polygons", delete_layer = TRUE, quiet = TRUE)

write.csv(discrepancies,
          file.path(out_dir, "trs_vs_pou_discrepancies.csv"), row.names = FALSE)

cat("\nWrote outputs to:", normalizePath(out_dir), "\n")
