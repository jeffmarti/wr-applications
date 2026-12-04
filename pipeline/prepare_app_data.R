# ==============================================================================
# prepare_app_data.R
# ------------------------------------------------------------------------------
# Turns the located + not-located CSVs (from hybrid_locations.R) into the
# compact files the app reads, and downloads the WRIA and county boundary
# layers (once) so the published app never has to fetch anything at startup.
#
# Input : newest pipeline/work/applications_located_*.csv
#         newest pipeline/work/applications_locate_failed_*.csv
#         pipeline/work/pou_status_*.csv  (same date stamp; place-of-use status)
# Output: data/applications.rds   list(records, unmapped, info, checks)
#         data/boundaries.rds     list(wria, county)
#         pipeline/work/location_checks_YYYYMMDD.csv
#           Located applications whose point falls more than CHECK_TOL_MI outside
#           the WRIA or county recorded in WRTS (or with no WRIA/county recorded).
#           Shown on the app's "Location Checks" tab; also in the weekly GitHub
#           Actions artifact, ready to send to Ecology.
#
# Run from the project root:  source("pipeline/prepare_app_data.R")
# REQUIRED PACKAGES: dplyr, readr, stringr, sf
# ==============================================================================

library(dplyr)
library(readr)
library(stringr)
library(sf)

# ==============================================================================
# SETTINGS
# ==============================================================================

WORK_DIR <- "pipeline/work"
OUT_DIR  <- "data"

# "Data current as of" date. NULL = take it from the geocoded file name.
DATA_DATE <- NULL

# Which export column drives the app's time slider (and the KMZ time stamps).
# Starting with the priority date, same as the Geocoder KMZ. If the export
# turns out to have an application-received date (check the column list
# printed by geocode_records.R), put that column's name here instead.
SLIDER_DATE_COL <- "Priority Date Claim First Use"

# Boundary layers rarely change. FALSE = reuse data/boundaries.rds if present.
REFRESH_BOUNDARIES <- FALSE

# Location checks: a point is flagged when it lies more than this distance
# outside the WRIA or county recorded in WRTS. Section and quarter centroids
# near a boundary can miss by a few tenths of a mile, which is not an error.
# (12/2/2026: 1 mi flagged 20 WRIA and 7 county mismatches of 4,031 points;
# below 1 mi the misses were mostly 0.1-0.3 mi boundary slivers.)
CHECK_TOL_MI <- 1

WRIA_GEOJSON_URL <- paste0(
  "https://services.arcgis.com/6lCKYNJLvwTXqrmp/arcgis/rest/services/",
  "ECY/FeatureServer/11/query?outFields=*&where=1%3D1&f=geojson"
)
COUNTY_GEOJSON_URL <- paste0(
  "https://tigerweb.geo.census.gov/arcgis/rest/services/TIGERweb/",
  "State_County/MapServer/11/query?where=STATE%3D'53'",
  "&outFields=NAME&f=geojson"
)

# ==============================================================================
# WRIA NAME LOOKUP (same as the low-flow-wr app -> labels like "17 — Quilcene-Snow")
# ==============================================================================

wria_names <- tribble(
  ~wria_num, ~wria_name,
  1L,  "Nooksack",               2L,  "San Juan",
  3L,  "Lower Skagit-Samish",    4L,  "Upper Skagit",
  5L,  "Stillaguamish",          6L,  "Island",
  7L,  "Snohomish",              8L,  "Cedar-Sammamish",
  9L,  "Duwamish-Green",        10L,  "Puyallup-White",
  11L, "Nisqually",             12L,  "Chambers-Clover",
  13L, "Deschutes",             14L,  "Kennedy-Goldsborough",
  15L, "Kitsap",                16L,  "Skokomish-Dosewallips",
  17L, "Quilcene-Snow",         18L,  "Elwha-Dungeness",
  19L, "Lyre-Hoko",             20L,  "Soleduc",
  21L, "Queets-Quinault",       22L,  "Lower Chehalis",
  23L, "Upper Chehalis",        24L,  "Willapa",
  25L, "Grays-Elochoman",       26L,  "Cowlitz",
  27L, "Lewis",                 28L,  "Salmon-Washougal",
  29L, "Wind-White Salmon",     30L,  "Klickitat",
  31L, "Rock-Glade",            32L,  "Walla Walla",
  33L, "Lower Snake",           34L,  "Palouse",
  35L, "Middle Snake",          36L,  "Esquatzel Coulee",
  37L, "Lower Yakima",          38L,  "Naches",
  39L, "Upper Yakima",          40L,  "Alkali-Squilchuck",
  41L, "Lower Crab",            42L,  "Grand Coulee",
  43L, "Upper Crab-Wilson",     44L,  "Moses Coulee",
  45L, "Wenatchee",             46L,  "Entiat",
  47L, "Chelan",                48L,  "Methow",
  49L, "Okanogan",              50L,  "Foster",
  51L, "Nespelem",              52L,  "Sanpoil",
  53L, "Lower Lake Roosevelt",  54L,  "Lower Spokane",
  55L, "Little Spokane",        56L,  "Hangman",
  57L, "Middle Spokane",        58L,  "Middle Lake Roosevelt",
  59L, "Colville",              60L,  "Kettle",
  61L, "Upper Lake Roosevelt",  62L,  "Pend Oreille"
)

# ==============================================================================
# HELPERS
# ==============================================================================

col_or_na <- function(df, name) {
  if (name %in% names(df)) df[[name]] else rep(NA_character_, nrow(df))
}

parse_date_flex <- function(x) {
  x <- na_if(str_trim(x), "")
  d <- as.Date(x, format = "%m/%d/%Y")
  iso <- is.na(d) & !is.na(x)
  d[iso] <- as.Date(x[iso], format = "%Y-%m-%d")
  d
}

newest <- function(pattern) {
  f <- list.files(WORK_DIR, pattern = pattern, full.names = TRUE)
  if (length(f) == 0) return(NULL)
  f[which.max(file.mtime(f))]
}

# Same as permit-events: points sharing a location are spread around a small
# ring (radius grows with stack size, capped ~400 m) so each can be clicked.
spread_stacked <- function(df) {
  df |>
    group_by(lon, lat) |>
    mutate(n_stack = n(), k = row_number()) |>
    ungroup() |>
    mutate(
      r_m      = if_else(n_stack > 1, pmin(80 + 15 * n_stack, 400), 0),
      ang      = 2 * pi * (k - 1) / n_stack,
      lat_sprd = lat + (r_m * sin(ang)) / 111320,
      lon_sprd = lon + (r_m * cos(ang)) / (111320 * cos(lat * pi / 180))
    ) |>
    select(-k, -r_m, -ang)
}

fetch_boundary <- function(url, label) {
  message("Downloading ", label, " ...")
  tryCatch({
    lyr <- st_read(url, quiet = TRUE) |> st_make_valid()
    lyr <- lyr |>
      st_transform(32610) |>
      st_simplify(dTolerance = 50, preserveTopology = TRUE) |>
      st_transform(4326)
    message("  ", label, ": ", nrow(lyr), " features")
    lyr
  }, error = function(e) {
    message("  WARNING - could not download ", label, ": ", e$message)
    NULL
  })
}

# One cleaned table, used for BOTH mapped and unmapped records
clean_records <- function(raw) {
  tibble(
    wr_doc_id    = col_or_na(raw, "WR Doc ID"),
    doc_number   = col_or_na(raw, "Record Document Number"),
    holder       = col_or_na(raw, "Person or Organization"),
    phase        = col_or_na(raw, "Phase"),
    stage        = col_or_na(raw, "Stage"),
    priority_raw = col_or_na(raw, "Priority Date Claim First Use"),
    purpose      = col_or_na(raw, "Purpose of Use"),
    qi           = col_or_na(raw, "Qi"),
    uom          = col_or_na(raw, "UOM"),
    qa           = col_or_na(raw, "Qa"),
    source_name  = col_or_na(raw, "First Source Name Listed"),
    WRIA         = col_or_na(raw, "WRIA"),
    county       = col_or_na(raw, "County"),
    trs          = col_or_na(raw, "TRS"),
    q            = col_or_na(raw, "Q"),
    qq           = col_or_na(raw, "QQ"),
    lon          = suppressWarnings(as.numeric(col_or_na(raw, "lon"))),
    lat          = suppressWarnings(as.numeric(col_or_na(raw, "lat"))),
    # From hybrid_locations.R: lon/lat above are the CHOSEN point;
    # trs_lon/trs_lat are the TRS (point of diversion) centroid
    trs_lon       = suppressWarnings(as.numeric(col_or_na(raw, "trs_lon"))),
    trs_lat       = suppressWarnings(as.numeric(col_or_na(raw, "trs_lat"))),
    loc_source    = col_or_na(raw, "loc_source"),
    loc_reason    = col_or_na(raw, "loc_reason"),
    pou_acres     = suppressWarnings(as.numeric(col_or_na(raw, "pou_acres"))),
    trs_to_pou_mi = suppressWarnings(as.numeric(col_or_na(raw, "trs_to_pou_mi"))),
    fail_reason  = col_or_na(raw, "fail_reason")
  ) |>
    mutate(
      priority_date = parse_date_flex(priority_raw),
      slider_date   = parse_date_flex(col_or_na(raw, SLIDER_DATE_COL)),
      # New vs Change. Anything unexpected is kept and reported in the summary.
      app_type = case_when(
        str_detect(phase, regex("^New Application$",    ignore_case = TRUE)) ~ "New Application",
        str_detect(phase, regex("^Change Application$", ignore_case = TRUE)) ~ "Change Application",
        TRUE ~ coalesce(phase, "Unknown")
      ),
      # Same rule as the low-flow-wr app: WRTS lists "Groundwater" as the
      # source name for wells; anything else is a named surface source.
      source_type = case_when(
        is.na(source_name) | str_trim(source_name) == "" ~ NA_character_,
        str_to_lower(str_trim(source_name)) == "groundwater" ~ "Groundwater",
        TRUE ~ "Surface Water"
      ),
      wria_num = suppressWarnings(as.integer(as.numeric(WRIA)))
    ) |>
    left_join(wria_names, by = "wria_num") |>
    mutate(wria_label = if_else(is.na(wria_num), NA_character_,
                                paste0(wria_num, " — ",
                                       coalesce(wria_name, paste0("WRIA ", wria_num)))))
}

# ==============================================================================
# STEP 1 — Read the located + not-located CSVs (from hybrid_locations.R)
# ==============================================================================

geo_file  <- newest("^applications_located_.*\\.csv$")
fail_file <- newest("^applications_locate_failed_.*\\.csv$")
if (is.null(geo_file)) stop("No applications_located_*.csv in ", WORK_DIR,
                            ". Run hybrid_locations.R first.")
message("Located file    : ", basename(geo_file))
message("Not located file: ", if (is.null(fail_file)) "(none)" else basename(fail_file))

read_chr <- function(f) read_csv(f, col_types = cols(.default = "c"),
                                 na = c("", "NA"), show_col_types = FALSE)

geo  <- clean_records(read_chr(geo_file))
fail <- if (is.null(fail_file)) clean_records(read_chr(geo_file)[0, ]) else
  clean_records(read_chr(fail_file))

# Place-of-use status from hybrid_locations.R (same date stamp as the located
# file). "live" = downloaded this run, "cache" = Ecology's map service was down
# and last good places of use were used, "none" = TRS points only.
status_file <- file.path(WORK_DIR, paste0("pou_status_",
                                          str_extract(basename(geo_file), "20\\d{6}"), ".csv"))
pou_info <- if (file.exists(status_file)) {
  read_csv(status_file, show_col_types = FALSE,
           col_types = cols(pou_status = "c", pou_date = "D",
                            max_pou_acres = "d", max_trs_dist_mi = "d",
                            .default = "c"))
} else {
  message("  WARNING - no ", basename(status_file), "; place-of-use status unknown")
  tibble(pou_status = NA_character_, pou_date = as.Date(NA),
         max_pou_acres = NA_real_, max_trs_dist_mi = NA_real_,
         pou_layer_url = NA_character_)
}

# ==============================================================================
# STEP 2 — Split: mapped (has lon/lat AND a priority date) vs unmapped
# ------------------------------------------------------------------------------
# The cumulative slider needs a date, so a geocoded record with no priority
# date can't be placed in time. It goes to the "Not Mapped" list with a reason
# instead of being silently dropped.
# ==============================================================================

if (!SLIDER_DATE_COL %in% names(read_chr(geo_file)))
  stop("SLIDER_DATE_COL '", SLIDER_DATE_COL, "' is not a column in the export.")

no_date <- geo |> filter(is.na(slider_date)) |>
  mutate(fail_reason = paste("No", SLIDER_DATE_COL, "in WRTS"))

records <- geo |>
  filter(!is.na(lon), !is.na(lat), !is.na(slider_date)) |>
  select(-fail_reason) |>
  spread_stacked()

unmapped <- bind_rows(fail, no_date) |>
  arrange(wria_num, doc_number)

outside <- sum(records$lon < -125 | records$lon > -116.5 |
                 records$lat < 45.4 | records$lat > 49.1)

# ==============================================================================
# STEP 3 — Data-currency info + save
# ==============================================================================

if (is.null(DATA_DATE)) {
  stamp <- str_extract(basename(geo_file), "20\\d{6}")
  DATA_DATE <- if (!is.na(stamp)) as.Date(stamp, "%Y%m%d") else as.Date(file.mtime(geo_file))
}

info <- list(
  data_date   = DATA_DATE,
  prepared_at = Sys.time(),
  source_file = basename(geo_file),
  n_total     = nrow(records) + nrow(unmapped),
  n_mapped    = nrow(records),
  n_unmapped  = nrow(unmapped),
  slider_col  = SLIDER_DATE_COL,
  # Location (hybrid) details, used by the app's sidebar and About/Not Mapped text
  n_located       = nrow(geo),                       # has a location (incl. no date)
  pct_located     = round(100 * nrow(geo) / max(nrow(geo) + nrow(fail), 1), 1),
  # Share of ALL active applications whose place of use is in Ecology's layer
  # 197 (whether or not the rule used the POU point). pou_acres is filled for
  # every application with a mapped POU; records not located have none.
  n_pou_mapped    = sum(!is.na(geo$pou_acres)) + sum(!is.na(fail$pou_acres)),
  pct_pou_mapped  = round(100 * (sum(!is.na(geo$pou_acres)) + sum(!is.na(fail$pou_acres))) /
                            max(nrow(geo) + nrow(fail), 1), 1),
  n_pou           = sum(records$loc_source == "Ecology POU", na.rm = TRUE),
  n_trs           = sum(records$loc_source == "PLSS TRS",    na.rm = TRUE),
  pou_status      = pou_info$pou_status[1],
  pou_date        = pou_info$pou_date[1],
  max_pou_acres   = pou_info$max_pou_acres[1],
  max_trs_dist_mi = pou_info$max_trs_dist_mi[1],
  # Address of Ecology's place-of-use layer used this run (Ecology moves the
  # map service between two addresses; NA if not reached)
  pou_layer_url   = if ("pou_layer_url" %in% names(pou_info)) pou_info$pou_layer_url[1] else NA_character_
)

dir.create(OUT_DIR, showWarnings = FALSE)
# (applications.rds is saved after the location checks, in STEP 4b)

# ==============================================================================
# STEP 4 — Boundary layers (WRIA + county), downloaded once
# ==============================================================================

bnd_file <- file.path(OUT_DIR, "boundaries.rds")

# Also re-download if an earlier run saved a file with a layer missing
bnd_incomplete <- file.exists(bnd_file) &&
  with(readRDS(bnd_file), is.null(wria) || is.null(county))

if (REFRESH_BOUNDARIES || !file.exists(bnd_file) || bnd_incomplete) {
  wria_sf   <- fetch_boundary(WRIA_GEOJSON_URL,   "WRIA boundaries")
  county_sf <- fetch_boundary(COUNTY_GEOJSON_URL, "WA county boundaries")
  
  if (!is.null(wria_sf)) {
    nr_col <- names(wria_sf)[str_detect(names(wria_sf),
                                        regex("NR$|NUM$|NUMBER$", ignore_case = TRUE))][1]
    nm_col <- names(wria_sf)[str_detect(names(wria_sf),
                                        regex("NM$|NAME$", ignore_case = TRUE))][1]
    if (is.na(nr_col)) stop("Could not find the WRIA number column in the WRIA layer.")
    wria_sf <- wria_sf |>
      mutate(WRIA = as.character(as.integer(.data[[nr_col]])),
             wria_display = paste0("WRIA ", WRIA, " — ",
                                   if (!is.na(nm_col)) .data[[nm_col]] else "")) |>
      select(WRIA, wria_display)
  }
  if (!is.null(county_sf)) county_sf <- county_sf |> select(NAME)
  
  # Never replace a good layer with a failed download
  old <- if (file.exists(bnd_file)) readRDS(bnd_file) else list(wria = NULL, county = NULL)
  saveRDS(list(wria   = if (is.null(wria_sf))   old$wria   else wria_sf,
               county = if (is.null(county_sf)) old$county else county_sf), bnd_file)
} else {
  message("Reusing existing ", bnd_file, " (set REFRESH_BOUNDARIES <- TRUE to re-download)")
}

bnd <- readRDS(bnd_file)

# ==============================================================================
# STEP 4b — Location checks: does each point fall in its recorded WRIA/county?
# ------------------------------------------------------------------------------
# Checks the point the app SHOWS (unspread), for every located application.
# Comparing the two checks suggests the likely cause:
#   outside both WRIA and county -> the location (TRS or POU) is likely wrong
#   outside county only          -> the County entry in WRTS is likely wrong
#   outside WRIA only            -> the WRIA entry, or the location, is wrong
# ==============================================================================

norm_county <- function(x) {
  str_to_lower(str_squish(str_remove(x, regex("\\s+county$", ignore_case = TRUE))))
}

run_location_checks <- function(pts_df, bnd) {
  if (is.null(bnd$wria) || is.null(bnd$county)) {
    message("  Location checks skipped - boundary layers missing")
    return(NULL)
  }
  pts <- pts_df |>
    filter(!is.na(lon), !is.na(lat)) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) |>
    st_transform(5070)

  wria <- bnd$wria |> st_transform(5070) |> st_make_valid() |>
    mutate(poly_wria = suppressWarnings(as.integer(WRIA))) |>
    filter(!is.na(poly_wria)) |>
    group_by(poly_wria) |> summarise(.groups = "drop")
  cnty <- bnd$county |> st_transform(5070) |> st_make_valid() |>
    mutate(poly_county = str_remove(NAME, regex("\\s+County$", ignore_case = TRUE))) |>
    group_by(poly_county) |> summarise(.groups = "drop")

  # Where each point actually falls
  first_hit <- function(hits, values) {
    vapply(hits, function(i) if (length(i)) as.character(values[i[1]]) else NA_character_,
           character(1))
  }
  pts$wria_at_point   <- suppressWarnings(as.integer(first_hit(st_intersects(pts, wria),
                                                               wria$poly_wria)))
  pts$county_at_point <- first_hit(st_intersects(pts, cnty), cnty$poly_county)

  # Distance from each point to its RECORDED WRIA / county (0 = inside)
  dist_to <- function(idx, polys) {
    out <- rep(NA_real_, nrow(pts))
    ok  <- !is.na(idx)
    if (any(ok)) out[ok] <- as.numeric(st_distance(pts[ok, ], polys[idx[ok], ],
                                                   by_element = TRUE)) / 1609.344
    round(out, 2)
  }
  i_w <- match(pts$wria_num, wria$poly_wria)
  i_c <- match(norm_county(pts$county), str_to_lower(cnty$poly_county))
  pts$mi_outside_wria   <- dist_to(i_w, wria)
  pts$mi_outside_county <- dist_to(i_c, cnty)

  st_drop_geometry(pts) |>
    mutate(
      wria_issue = case_when(
        is.na(wria_num)                    ~ "WRIA not recorded in WRTS",
        is.na(i_w)                         ~ "Recorded WRIA not recognized",
        mi_outside_wria > CHECK_TOL_MI     ~ "Outside recorded WRIA",
        TRUE                               ~ NA_character_),
      county_issue = case_when(
        is.na(county) | str_trim(county) == "" ~ "County not recorded in WRTS",
        is.na(i_c)                         ~ "Recorded county not recognized",
        mi_outside_county > CHECK_TOL_MI   ~ "Outside recorded county",
        TRUE                               ~ NA_character_),
      likely_cause = case_when(
        !is.na(wria_issue) & !is.na(county_issue) &
          str_detect(wria_issue, "^Outside") & str_detect(county_issue, "^Outside") ~
          paste0("Location likely wrong (check ",
                 if_else(loc_source == "Ecology POU", "Ecology's mapped POU", "the TRS"), ")"),
        str_detect(coalesce(county_issue, ""), "^Outside") & is.na(wria_issue) ~
          "County entry in WRTS likely wrong (point is in the recorded WRIA)",
        str_detect(coalesce(wria_issue, ""), "^Outside") & is.na(county_issue) ~
          paste0("WRIA entry in WRTS, or the ",
                 if_else(loc_source == "Ecology POU", "mapped POU", "TRS"), ", is wrong"),
        str_detect(coalesce(wria_issue, ""), "^Outside") |
          str_detect(coalesce(county_issue, ""), "^Outside") ~
          "Check the WRIA/county entries in WRTS and the location",
        TRUE ~ "WRIA/county missing or unrecognized in WRTS")
    ) |>
    filter(!is.na(wria_issue) | !is.na(county_issue)) |>
    left_join(wria_names |> rename(wria_at_point = wria_num, wria_at_point_name = wria_name),
              by = "wria_at_point") |>
    mutate(
      issue = str_c(coalesce(wria_issue, ""),
                    if_else(!is.na(wria_issue) & !is.na(county_issue), "; ", ""),
                    coalesce(county_issue, "")),
      wria_at_point_label = if_else(is.na(wria_at_point), NA_character_,
                                    paste0(wria_at_point, " — ",
                                           coalesce(wria_at_point_name,
                                                    paste0("WRIA ", wria_at_point)))),
      sort_mi = pmax(coalesce(mi_outside_wria, 0), coalesce(mi_outside_county, 0))
    ) |>
    arrange(desc(sort_mi), doc_number) |>
    select(issue, likely_cause, doc_number, wr_doc_id, holder, app_type, phase, stage,
           wria_label, wria_at_point_label, mi_outside_wria,
           county, county_at_point, mi_outside_county,
           trs, q, qq, loc_source, loc_reason, lon, lat)
}

checks <- run_location_checks(geo, bnd)

if (!is.null(checks)) {
  info$check_tol_mi    <- CHECK_TOL_MI
  info$n_check_total   <- nrow(checks)
  info$n_check_wria    <- sum(str_detect(checks$issue, "Outside recorded WRIA"))
  info$n_check_county  <- sum(str_detect(checks$issue, "Outside recorded county"))
  info$n_check_missing <- sum(str_detect(checks$issue, "not recorded|not recognized"))
  checks_file <- file.path(WORK_DIR, paste0("location_checks_",
                                            format(DATA_DATE, "%Y%m%d"), ".csv"))
  # write_excel_csv adds a byte-order mark so Excel shows the "—" in WRIA labels
  write_excel_csv(checks, checks_file, na = "")
}

saveRDS(list(records = records, unmapped = unmapped, info = info, checks = checks),
        file.path(OUT_DIR, "applications.rds"))

# ==============================================================================
# STEP 5 — Validation summary (check these each refresh)
# ==============================================================================

cat("\n================ APP DATA SUMMARY ================\n")
cat("Data current as of          :", format(DATA_DATE, "%m/%d/%Y"), "\n")
cat("Records in export           :", info$n_total, "\n")
cat("Mapped                      :", nrow(records), "\n")
cat("  at Ecology place of use   :", info$n_pou, "\n")
cat("  at PLSS TRS centroid      :", info$n_trs, "\n")
cat("POU mapped by Ecology       :", info$n_pou_mapped,
    sprintf("(%.1f%% of active applications)", info$pct_pou_mapped), "\n")
cat("Place-of-use source         :", coalesce(toupper(info$pou_status), "UNKNOWN"),
    if (!identical(info$pou_status, "live")) "  <-- CHECK" else "", "\n")
cat("Not mapped                  :", nrow(unmapped), "\n")
if (nrow(unmapped) > 0) print(table(unmapped$fail_reason, useNA = "ifany"))
cat("Application type (mapped):\n"); print(table(records$app_type, useNA = "ifany"))
unexpected <- setdiff(unique(records$app_type), c("New Application", "Change Application"))
if (length(unexpected) > 0) cat("  <-- CHECK unexpected phase value(s):",
                                paste(unexpected, collapse = ", "), "\n")
cat("Source type (mapped):\n"); print(table(records$source_type, useNA = "ifany"))
if (nrow(records) > 0) {
  cat("Slider dates range          :", format(min(records$slider_date), "%m/%d/%Y"), "to",
      format(max(records$slider_date), "%m/%d/%Y"), "\n")
  cat("Slider dates by type (earliest / median / latest):\n")
  print(records |> group_by(app_type) |>
          summarise(earliest = min(slider_date), median = median(slider_date),
                    latest = max(slider_date), .groups = "drop"))
  n_old_chg <- sum(records$app_type == "Change Application" &
                     records$slider_date < as.Date("1990-01-01"))
  # Checked 10/16/2026: spot-checked pre-1990 change applications are genuine
  # old filings. Kept as an informational count only.
  if (n_old_chg > 0) cat("  (info)", n_old_chg, "change applications dated before 1990\n")
}
cat("Points outside WA bounds    :", outside, if (outside > 0) "  <-- CHECK" else "", "\n")
if (!is.null(checks)) {
  cat("Location checks (>", CHECK_TOL_MI, "mi)  :", nrow(checks), "records\n")
  cat("  outside recorded WRIA     :", info$n_check_wria, "\n")
  cat("  outside recorded county   :", info$n_check_county, "\n")
  cat("  WRIA/county not recorded  :", info$n_check_missing, "\n")
  cat("  list written to           :", basename(checks_file), "\n")
} else {
  cat("Location checks             : SKIPPED (boundary layers missing)  <-- CHECK\n")
}
cat("WRIA polygons               :", if (is.null(bnd$wria)) "MISSING" else nrow(bnd$wria),
    " (expect 62)\n")
cat("County polygons             :", if (is.null(bnd$county)) "MISSING" else nrow(bnd$county),
    " (expect 39)\n")
cat("==================================================\n")