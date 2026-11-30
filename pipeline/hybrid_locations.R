# ==============================================================================
# hybrid_locations.R
# ------------------------------------------------------------------------------
# Pipeline step 3 of 4 (runs between geocode_records.R and prepare_app_data.R).
#
# Chooses ONE location per application:
#   "PLSS TRS"     - the TRS centroid from geocode_records.R. The TRS in WRTS
#                    is the POINT OF DIVERSION / WITHDRAWAL.
#   "Ecology POU"  - a point inside the place-of-use polygon Ecology has mapped
#                    (Water Resources Map Service, MapServer layer 197).
#
# DECISION RULE (thresholds in SETTINGS)
#   The map represents the point of diversion/withdrawal. A POU point is used
#   only when it is a MORE PRECISE stand-in for that location:
#     POU <= MAX_POU_ACRES and TRS within MAX_TRS_DIST_MI of it -> Ecology POU
#     POU >  MAX_POU_ACRES (municipal / irrigation district)    -> PLSS TRS
#     TRS >  MAX_TRS_DIST_MI from POU (river pumps, trust water) -> PLSS TRS
#     POU only (TRS could not be geocoded)                       -> Ecology POU
#     TRS only (no POU mapped)                                   -> PLSS TRS
#
# IF ECOLOGY'S MAP SERVICE IS DOWN ("on lunch break")
#   This step never stops the pipeline. Every successful run saves the POU
#   points to pipeline/cache/pou_points_cache.csv (committed by GitHub Actions).
#   If layer 197 can't be reached, or returns far fewer places of use than
#   last time, last good POU points are used from that cache instead.
#   If there is no cache either, every application uses its TRS point.
#   The status ("live", "cache" or "none") is passed to the app, which says
#   so in the sidebar.
#
# Input : newest pipeline/work/applications_geocoded_YYYYMMDD.csv
#         newest pipeline/work/applications_geocode_failed_YYYYMMDD.csv
# Output: pipeline/work/applications_located_YYYYMMDD.csv      (has a location)
#         pipeline/work/applications_locate_failed_YYYYMMDD.csv (no location)
#         pipeline/work/pou_status_YYYYMMDD.csv                 (one-row status)
#         pipeline/cache/pou_points_cache.csv                   (on success)
#   YYYYMMDD is the date stamp of the geocoded file, so the files line up.
#   The two applications_ files keep every column of the geocode output, with
#   lon/lat set to the CHOSEN point, plus: trs_lon, trs_lat, loc_source,
#   loc_reason, pou_acres, trs_to_pou_mi.
#
# Run from the project root:  source("pipeline/hybrid_locations.R")
# REQUIRED PACKAGES: dplyr, readr, stringr, httr2, jsonlite, sf
# ==============================================================================

library(dplyr)
library(readr)
library(stringr)
library(httr2)
library(jsonlite)
library(sf)

# ==============================================================================
# SETTINGS
# ==============================================================================

WORK_DIR       <- "pipeline/work"
POU_CACHE_FILE <- "pipeline/cache/pou_points_cache.csv"

# Decision rule thresholds
MAX_POU_ACRES   <- 640   # one section; larger POUs fall back to the TRS point
MAX_TRS_DIST_MI <- 1     # TRS point must be within this distance of the POU

# Layer 197 request settings
CHUNK_SIZE <- 200        # WR_DOC_IDs per request (~1 MB of GeoJSON each)
PAUSE_S    <- 0.5        # polite pause between requests

# If layer 197 answers but returns fewer than this fraction of the places of
# use in the cache, treat the answer as incomplete and use the cache instead.
MIN_LIVE_FRACTION <- 0.5

POU_URL <- paste0(
  "https://gis.ecology.wa.gov/serverext/rest/services/WR/",
  "Ecology_Water_Resources_Map_Service/MapServer/197/query"
)

# Ecology's server returns 403 for R's default user-agent
BROWSER_UA <- paste(
  "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36",
  "(KHTML, like Gecko) Chrome/131.0 Safari/537.36"
)

WORK_CRS <- 5070          # CONUS Albers, meters - for areas and distances
M_PER_MI <- 1609.344

# Wording shown in the app's popups ("Location basis") and CSV downloads
REASONS <- c(
  pou_ok   = "Ecology-mapped place of use",
  pou_only = "Ecology-mapped place of use (TRS could not be geocoded)",
  big      = paste0("PLSS centroid, point of diversion/withdrawal ",
                    "(place of use over ", MAX_POU_ACRES, " acres)"),
  far      = paste0("PLSS centroid, point of diversion/withdrawal ",
                    "(more than ", MAX_TRS_DIST_MI, " mile from place of use)"),
  nopou    = paste0("PLSS centroid, point of diversion/withdrawal ",
                    "(place of use not mapped by Ecology)"),
  unavail  = paste0("PLSS centroid, point of diversion/withdrawal ",
                    "(Ecology map service unavailable at last refresh)")
)

# ==============================================================================
# HELPERS
# ==============================================================================

newest <- function(pattern) {
  f <- list.files(WORK_DIR, pattern = pattern, full.names = TRUE)
  if (length(f) == 0) return(NULL)
  f[which.max(file.mtime(f))]
}

read_chr <- function(f) read_csv(f, col_types = cols(.default = "c"),
                                 na = c("", "NA"), show_col_types = FALSE)

# One request to layer 197. Returns an sf object, or NULL if none are mapped.
# Any server problem is an error (caught by fetch_pou_live's caller).
get_pou_chunk <- function(ids) {
  resp <- request(POU_URL) |>
    req_url_query(
      where             = paste0("WR_DOC_ID IN (", paste(ids, collapse = ","), ")"),
      outFields         = "WR_DOC_ID",
      returnGeometry    = "true",
      outSR             = 4326,
      geometryPrecision = 6,
      f                 = "geojson"
    ) |>
    req_user_agent(BROWSER_UA) |>
    req_timeout(90) |>
    req_retry(max_tries = 3, backoff = ~ 5) |>
    req_error(is_error = function(resp) FALSE) |>
    req_perform()

  if (resp_status(resp) != 200) {
    stop("HTTP ", resp_status(resp), " from layer 197")
  }
  txt    <- resp_body_string(resp)
  parsed <- fromJSON(txt, simplifyVector = FALSE)
  if (!is.null(parsed$error)) stop("ArcGIS error: ", parsed$error$message)
  if (length(parsed$features) == 0) return(NULL)
  if (length(parsed$features) >= 2000) {
    stop("A request returned 2000+ polygons (server limit) - lower CHUNK_SIZE")
  }
  st_read(txt, quiet = TRUE) |> select(WR_DOC_ID)
}

fetch_pou_live <- function(ids) {
  chunks <- split(ids, ceiling(seq_along(ids) / CHUNK_SIZE))
  out <- vector("list", length(chunks))
  for (i in seq_along(chunks)) {
    out[[i]] <- get_pou_chunk(chunks[[i]])
    message("  layer 197 request ", i, " of ", length(chunks))
    Sys.sleep(PAUSE_S)
  }
  got <- Filter(Negate(is.null), out)
  if (length(got) == 0) stop("layer 197 returned no places of use at all")
  do.call(rbind, got)
}

# Polygons -> one row per application: a point inside the place of use, its
# area, and the distance from the application's TRS point to the polygon.
build_pou_table <- function(pou_raw, trs_pts) {
  pou_doc <- pou_raw |>
    mutate(WR_DOC_ID = as.integer(WR_DOC_ID)) |>
    st_zm() |>                             # layer has Z values; drop them
    st_transform(WORK_CRS) |>
    st_make_valid() |>
    filter(!st_is_empty(geometry)) |>
    group_by(WR_DOC_ID) |>
    summarise(pou_n_polygons = n(),
              geometry = st_union(geometry), # merge multi-parcel POUs
              .groups = "drop") |>
    mutate(pou_acres = round(as.numeric(st_area(geometry)) / 4046.856, 1))

  # st_point_on_surface() always lands inside the shape (a true centroid can
  # fall outside an irregular or multi-part polygon)
  pou_pts <- suppressWarnings(st_point_on_surface(pou_doc))
  xy      <- st_coordinates(st_transform(pou_pts, 4326))

  # Distance TRS point -> polygon (0 = inside), for applications with a TRS
  idx  <- match(pou_doc$WR_DOC_ID, trs_pts$WR_DOC_ID)
  has  <- !is.na(idx)
  dist <- rep(NA_real_, nrow(pou_doc))
  if (any(has)) {
    dist[has] <- as.numeric(st_distance(trs_pts[idx[has], ], pou_doc[has, ],
                                        by_element = TRUE)) / M_PER_MI
  }

  tibble(
    WR_DOC_ID      = pou_doc$WR_DOC_ID,
    pou_lon        = round(xy[, 1], 6),
    pou_lat        = round(xy[, 2], 6),
    pou_acres      = pou_doc$pou_acres,
    pou_n_polygons = pou_doc$pou_n_polygons,
    trs_to_pou_mi  = round(dist, 2),
    fetched        = Sys.Date()
  )
}

# ==============================================================================
# STEP 1 — Read the geocode output (located + failed records)
# ==============================================================================

geo_file  <- newest("^applications_geocoded_.*\\.csv$")
fail_file <- newest("^applications_geocode_failed_.*\\.csv$")
if (is.null(geo_file)) stop("No applications_geocoded_*.csv in ", WORK_DIR,
                            ". Run geocode_records.R first.")
stamp <- str_extract(basename(geo_file), "20\\d{6}")
if (is.na(stamp)) stamp <- format(Sys.Date(), "%Y%m%d")
message("Geocoded file: ", basename(geo_file))
message("Failed file  : ", if (is.null(fail_file)) "(none)" else basename(fail_file))

geo  <- read_chr(geo_file)
fail <- if (is.null(fail_file)) geo[0, ] else read_chr(fail_file)

recs <- bind_rows(geo, fail) |>
  mutate(WR_DOC_ID = suppressWarnings(as.integer(`WR Doc ID`)),
         trs_lon   = suppressWarnings(as.numeric(lon)),
         trs_lat   = suppressWarnings(as.numeric(lat)))

n_dupes <- sum(duplicated(recs$WR_DOC_ID[!is.na(recs$WR_DOC_ID)]))
if (n_dupes > 0) {
  warning(n_dupes, " duplicate WR Doc IDs; keeping the first of each.")
  recs <- recs |> distinct(WR_DOC_ID, .keep_all = TRUE)
}

all_ids <- sort(unique(na.omit(recs$WR_DOC_ID)))

trs_pts <- recs |>
  filter(!is.na(WR_DOC_ID), !is.na(trs_lon), !is.na(trs_lat)) |>
  select(WR_DOC_ID, trs_lon, trs_lat) |>
  st_as_sf(coords = c("trs_lon", "trs_lat"), crs = 4326) |>
  st_transform(WORK_CRS)

message(length(all_ids), " applications | ", nrow(trs_pts), " with a TRS point")

# ==============================================================================
# STEP 2 — Places of use: live from layer 197, else cache, else none
# ==============================================================================

cache <- if (file.exists(POU_CACHE_FILE)) {
  read_csv(POU_CACHE_FILE, col_types = "idddidD", show_col_types = FALSE)
} else NULL

message("Requesting places of use from Ecology layer 197 ...")
pou_live <- tryCatch({
  build_pou_table(fetch_pou_live(all_ids), trs_pts)
}, error = function(e) {
  message("  WARNING - Ecology layer 197 not available: ", conditionMessage(e))
  NULL
})

# An answer with far fewer places of use than last time is suspect
if (!is.null(pou_live) && !is.null(cache) &&
    nrow(pou_live) < MIN_LIVE_FRACTION * nrow(cache)) {
  message("  WARNING - layer 197 returned only ", nrow(pou_live),
          " places of use (cache has ", nrow(cache), "). Treating as incomplete.")
  pou_live <- NULL
}

if (!is.null(pou_live)) {
  pou_status <- "live"
  pou_tbl    <- pou_live
  pou_date   <- Sys.Date()
  dir.create(dirname(POU_CACHE_FILE), showWarnings = FALSE, recursive = TRUE)
  write_csv(pou_tbl |> arrange(WR_DOC_ID), POU_CACHE_FILE, na = "")
  message("  ", nrow(pou_tbl), " places of use downloaded; cache updated")
} else if (!is.null(cache) && nrow(cache) > 0) {
  pou_status <- "cache"
  pou_tbl    <- cache |> filter(WR_DOC_ID %in% all_ids)
  pou_date   <- max(cache$fetched, na.rm = TRUE)
  message("  Using cached places of use from ", format(pou_date, "%m/%d/%Y"),
          " (", nrow(pou_tbl), " match current applications)")
} else {
  pou_status <- "none"
  pou_tbl    <- tibble(WR_DOC_ID = integer(), pou_lon = double(), pou_lat = double(),
                       pou_acres = double(), pou_n_polygons = integer(),
                       trs_to_pou_mi = double(), fetched = as.Date(character()))
  pou_date   <- as.Date(NA)
  message("  No cache either - every application will use its TRS point this run")
}

# ==============================================================================
# STEP 3 — Apply the decision rule
# ==============================================================================

out <- recs |>
  left_join(pou_tbl |> select(-fetched), by = "WR_DOC_ID") |>
  mutate(
    has_trs = !is.na(trs_lon) & !is.na(trs_lat),
    has_pou = !is.na(pou_lon) & !is.na(pou_lat),
    loc_key = case_when(
      has_pou & has_trs & pou_acres > MAX_POU_ACRES                       ~ "big",
      has_pou & has_trs & coalesce(trs_to_pou_mi, Inf) > MAX_TRS_DIST_MI ~ "far",
      has_pou & has_trs                                                   ~ "pou_ok",
      has_pou                                                             ~ "pou_only",
      has_trs & pou_status != "live"                                      ~ "unavail",
      has_trs                                                             ~ "nopou",
      TRUE                                                                ~ NA_character_
    ),
    loc_source  = case_when(loc_key %in% c("pou_ok", "pou_only") ~ "Ecology POU",
                            !is.na(loc_key)                     ~ "PLSS TRS",
                            TRUE                                ~ NA_character_),
    loc_reason  = unname(REASONS[loc_key]),
    lon         = if_else(loc_source == "Ecology POU", pou_lon, trs_lon),
    lat         = if_else(loc_source == "Ecology POU", pou_lat, trs_lat),
    # rescued records no longer have a failure reason
    fail_reason = if_else(is.na(loc_key), fail_reason, NA_character_)
  )

# Sanity check: by construction, a POU point is never used when the TRS point
# is beyond the distance limit
n_bad <- sum(out$loc_key == "pou_ok" & out$trs_to_pou_mi > MAX_TRS_DIST_MI, na.rm = TRUE)
if (n_bad > 0) warning(n_bad, " POU points broke the distance rule - check STEP 3.")

# ==============================================================================
# STEP 4 — Write outputs (same layout as the geocode files, plus new columns)
# ==============================================================================

final_cols <- c(setdiff(names(geo), c("fail_reason")),
                "trs_lon", "trs_lat", "loc_source", "loc_reason",
                "pou_acres", "trs_to_pou_mi")

located <- out |> filter(!is.na(lon), !is.na(lat)) |> select(all_of(final_cols))
failed  <- out |> filter(is.na(lon) | is.na(lat)) |> select(all_of(final_cols), fail_reason)

out_ok     <- file.path(WORK_DIR, paste0("applications_located_", stamp, ".csv"))
out_fail   <- file.path(WORK_DIR, paste0("applications_locate_failed_", stamp, ".csv"))
out_status <- file.path(WORK_DIR, paste0("pou_status_", stamp, ".csv"))

write_csv(located, out_ok,   na = "")
write_csv(failed,  out_fail, na = "")
write_csv(tibble(pou_status      = pou_status,
                 pou_date        = pou_date,
                 max_pou_acres   = MAX_POU_ACRES,
                 max_trs_dist_mi = MAX_TRS_DIST_MI), out_status, na = "")

# ==============================================================================
# STEP 5 — Summary
# ==============================================================================

cat("\n================ LOCATION SUMMARY ================\n")
cat("Place-of-use source         :", toupper(pou_status),
    if (pou_status == "cache") paste0("(from ", format(pou_date, "%m/%d/%Y"), ")  <-- CHECK")
    else if (pou_status == "none") "  <-- CHECK: layer 197 down and no cache" else "", "\n")
cat("Applications                :", nrow(out), "\n")
cat("Located                     :", nrow(located),
    sprintf("(%.1f%%)", 100 * nrow(located) / max(nrow(out), 1)), "\n")
cat("Not located                 :", nrow(failed), "\n")
cat("Rule (POU <=", MAX_POU_ACRES, "ac and TRS within", MAX_TRS_DIST_MI, "mi):\n")
print(out |> filter(!is.na(loc_key)) |>
        mutate(loc_key = factor(loc_key, levels = names(REASONS))) |>
        count(loc_source, loc_key, .drop = TRUE) |>
        mutate(pct = round(100 * n / sum(n), 1)))
cat("Wrote                       :", basename(out_ok), "|", basename(out_fail), "\n")
cat("==================================================\n")
