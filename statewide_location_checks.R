# ==============================================================================
# statewide_location_checks.R
# ------------------------------------------------------------------------------
# ONE-OFF CHECK (not part of the weekly pipeline).
#
# Runs the app's WRIA / county location check on a large statewide WRTS export:
# each water right's TRS (the POINT OF WITHDRAWAL) is geocoded to its PLSS
# section / quarter / quarter-quarter centroid, and that point is compared with
# the WRIA and county recorded in WRTS (which also describe the point of
# withdrawal). A right is listed when its point lies more than CHECK_TOL_MI
# outside the recorded WRIA or county, or WRTS has no WRIA / county recorded.
#
# Same geocoding as pipeline/geocode_records.R and same check as
# pipeline/prepare_app_data.R, so results are comparable with the app's
# "Location Checks" tab.
#
# INPUT
#   statewide/<newest .xlsx>      WRTS "Water Right Search" export (any size;
#                                 only Status = Active rows are checked)
#   pipeline/cache/section_bbox_cache.csv
#                                 the app's PLSS section cache - READ ONLY here
#   data/boundaries.rds           the app's WRIA + county polygons
#
# OUTPUT (all in statewide/, which .gitignore keeps off GitHub)
#   section_bbox_cache_statewide.csv      sections looked up by THIS script
#   statewide_location_checks_YYYYMMDD.csv  flagged rights (Excel-friendly)
#   statewide_summary_by_phase_YYYYMMDD.csv checked / flagged / rate by phase
#   statewide_points_YYYYMMDD.gpkg        every placed point with its check
#                                         result (layer "points"), for QGIS
#
# HOW TO RUN (from the project root - open wr-applications.Rproj first)
#   1. Quick first pass, cached sections only (~95% of rights, a few minutes):
#        leave QUICK_PASS <- TRUE, then  source("statewide_location_checks.R")
#   2. Complete run: set QUICK_PASS <- FALSE and run again. Sections not yet
#      cached are looked up from BLM (~1,000 sections, roughly 20-30 minutes,
#      once). Progress is saved every 25 sections, so if it stops, just run
#      it again and it picks up where it left off.
#
# REQUIRED PACKAGES: dplyr, readr, stringr, httr2, readxl, sf
# ==============================================================================

library(dplyr)
library(readr)
library(stringr)
library(httr2)
library(readxl)
library(sf)

# ==============================================================================
# SETTINGS
# ==============================================================================

QUICK_PASS <- FALSE       # TRUE = cached sections only; FALSE = also ask BLM

STATEWIDE_DIR   <- "statewide"
APP_CACHE_FILE  <- "pipeline/cache/section_bbox_cache.csv"       # read only
OWN_CACHE_FILE  <- file.path(STATEWIDE_DIR, "section_bbox_cache_statewide.csv")
BOUNDARIES_FILE <- "data/boundaries.rds"

CHECK_TOL_MI <- 1        # same tolerance as the app's Location Checks tab
PAUSE_S      <- 0.5      # polite pause between BLM requests

BLM_URL <- "https://gis.blm.gov/arcgis/rest/services/Cadastral/BLM_Natl_PLSS_CadNSDI/MapServer/2/query"

# ==============================================================================
# READING THE WRTS EXPORT (same as pipeline/geocode_records.R)
# ==============================================================================

norm <- function(x) str_to_lower(str_remove_all(x, "[^A-Za-z0-9]"))

read_wrts_export <- function(path) {
  sheets <- excel_sheets(path)
  sheet  <- sheets[str_detect(sheets, regex("print", ignore_case = TRUE))][1]
  if (is.na(sheet)) sheet <- sheets[1]
  peek <- read_excel(path, sheet = sheet, col_names = FALSE, n_max = 40,
                     col_types = "text", .name_repair = "minimal")
  hdr_row <- which(apply(peek, 1, function(r) any(norm(r) == "wrdocid")))[1]
  if (is.na(hdr_row)) stop("No 'WR Doc ID' header in the first 40 rows of ",
                           basename(path), call. = FALSE)
  df <- read_excel(path, sheet = sheet, skip = hdr_row - 1,
                   col_types = "text", .name_repair = "unique_quiet")
  id_col <- names(df)[norm(names(df)) == "wrdocid"][1]
  df[str_detect(str_trim(df[[id_col]]), "^\\d+$") %in% TRUE, ]
}

# ==============================================================================
# GEOCODING HELPERS (same as pipeline/geocode_records.R)
# ==============================================================================

build_frstdivid <- function(twp_num, twp_dir, rng_num, rng_dir, sec_num, div_type = "SN") {
  paste0("WA33",
         str_pad(twp_num, 3, "left", "0"), "0", twp_dir,
         str_pad(rng_num, 3, "left", "0"), "0", rng_dir,
         "0", div_type,
         str_pad(sec_num, 2, "left", "0"), "0")
}

query_bbox <- function(fid) {
  resp <- tryCatch(
    request(BLM_URL) |>
      req_url_query(where = sprintf("FRSTDIVID = '%s'", fid), outFields = "FRSTDIVID",
                    returnGeometry = "true", outSR = "4326", f = "geojson") |>
      req_timeout(30) |>
      req_retry(max_tries = 3, backoff = ~ 2) |>
      req_perform(),
    error = function(e) { message("  API error for ", fid, ": ", conditionMessage(e)); NULL })
  if (is.null(resp)) return(NULL)
  gj <- tryCatch(resp_body_json(resp, check_type = FALSE, simplifyVector = FALSE),
                 error = function(e) NULL)
  if (is.null(gj) || !is.null(gj$error)) return(NULL)
  if (length(gj$features) == 0) return("none")
  xy <- unlist(lapply(gj$features, function(f) f$geometry$coordinates))
  xs <- xy[c(TRUE, FALSE)]; ys <- xy[c(FALSE, TRUE)]
  c(xmin = min(xs), ymin = min(ys), xmax = max(xs), ymax = max(ys))
}

lookup_section <- function(twp_num, twp_dir, rng_num, rng_dir, sec_num) {
  for (dt in c("SN", "PB")) {
    r <- query_bbox(build_frstdivid(twp_num, twp_dir, rng_num, rng_dir, sec_num, dt))
    if (is.null(r)) return(list(status = "error"))
    if (!identical(r, "none")) return(list(status = "ok", div_type = dt, bbox = r))
    Sys.sleep(0.3)
  }
  list(status = "none")
}

quarter_frac <- function(dir) {
  switch(dir,
         "NE" = c(x = 0.75, y = 0.75), "NW" = c(x = 0.25, y = 0.75),
         "SE" = c(x = 0.75, y = 0.25), "SW" = c(x = 0.25, y = 0.25),
         c(x = 0.50, y = 0.50))
}

qq_point <- function(xmin, ymin, xmax, ymax, q, qq) {
  dx <- xmax - xmin; dy <- ymax - ymin
  has_q  <- !is.na(q)  && q  != ""
  has_qq <- !is.na(qq) && qq != ""
  if (!has_q) return(c((xmin + xmax) / 2, (ymin + ymax) / 2))
  qf <- quarter_frac(q)
  qx0 <- xmin + dx * (qf[["x"]] - 0.25); qx1 <- xmin + dx * (qf[["x"]] + 0.25)
  qy0 <- ymin + dy * (qf[["y"]] - 0.25); qy1 <- ymin + dy * (qf[["y"]] + 0.25)
  if (!has_qq) return(c((qx0 + qx1) / 2, (qy0 + qy1) / 2))
  qqf <- quarter_frac(qq)
  c(qx0 + (qx1 - qx0) * qqf[["x"]], qy0 + (qy1 - qy0) * qqf[["y"]])
}

read_cache <- function(f) {
  if (!file.exists(f)) {
    return(tibble(plss_key = character(), div_type = character(), xmin = double(),
                  ymin = double(), xmax = double(), ymax = double(),
                  fetched = as.Date(character())))
  }
  read_csv(f, col_types = "ccddddD", show_col_types = FALSE)
}

# ==============================================================================
# STEP 1 — Read the statewide export (active rights only) and parse TRS
# ==============================================================================

in_file <- list.files(STATEWIDE_DIR, pattern = "\\.xlsx$", full.names = TRUE)
in_file <- in_file[!str_detect(basename(in_file), "^~\\$")]      # Excel lock files
if (length(in_file) == 0) stop("No .xlsx export in ", STATEWIDE_DIR, "/")
in_file <- in_file[which.max(file.mtime(in_file))]
message("Reading ", basename(in_file), " (a large export takes a minute) ...")

wr_all <- read_wrts_export(in_file)
wr <- wr_all |> filter(str_to_lower(str_trim(Status)) == "active")
message("  ", nrow(wr_all), " records; ", nrow(wr), " with Status = Active")
for (cl in c("Q", "QQ")) if (!cl %in% names(wr)) wr[[cl]] <- NA_character_

wr <- wr |>
  distinct(`WR Doc ID`, .keep_all = TRUE) |>
  mutate(
    twp_num  = str_match(TRS, "T([0-9.]+)[NS]")[, 2] |> as.numeric() |> round(),
    twp_dir  = str_match(TRS, "T[0-9.]+([NS])")[, 2],
    rng_num  = str_match(TRS, "R([0-9.]+)[EW]")[, 2] |> as.numeric() |> round(),
    rng_dir  = str_match(TRS, "R[0-9.]+([EW])")[, 2],
    sec_num  = str_extract(TRS, "(?<=/)[0-9]+$") |> as.integer(),
    plss_key = if_else(is.na(twp_num) | is.na(rng_num) | is.na(sec_num) |
                         is.na(twp_dir) | is.na(rng_dir), NA_character_,
                       paste0("T", twp_num, twp_dir, "_R", rng_num, rng_dir, "_S", sec_num))
  )

secs <- wr |> filter(!is.na(plss_key)) |>
  distinct(plss_key, twp_num, twp_dir, rng_num, rng_dir, sec_num)

# ==============================================================================
# STEP 2 — Sections: app cache (read only) + this script's own cache
# ==============================================================================

dir.create(STATEWIDE_DIR, showWarnings = FALSE)
app_cache <- read_cache(APP_CACHE_FILE) |>
  filter(div_type == "NONE" | !(is.na(xmin) | is.na(ymin) | is.na(xmax) | is.na(ymax)))
own_cache <- read_cache(OWN_CACHE_FILE)

# A section looked up by this script wins over the app cache's entry
cache  <- bind_rows(own_cache, anti_join(app_cache, own_cache, by = "plss_key"))
to_get <- secs |> anti_join(cache, by = "plss_key")

message(nrow(secs), " unique sections | ", nrow(secs) - nrow(to_get), " cached | ",
        nrow(to_get), " not cached")

n_err <- 0
if (nrow(to_get) > 0 && QUICK_PASS) {
  message("  QUICK_PASS = TRUE: skipping the ", nrow(to_get), " uncached sections ",
          "(set QUICK_PASS <- FALSE for a complete run)")
} else if (nrow(to_get) > 0) {
  message("  Looking up ", nrow(to_get), " sections from BLM (progress saved every 25)")
  for (i in seq_len(nrow(to_get))) {
    s <- to_get[i, ]
    r <- lookup_section(s$twp_num, s$twp_dir, s$rng_num, s$rng_dir, s$sec_num)
    if (r$status == "error") { n_err <- n_err + 1; next }
    own_cache <- bind_rows(own_cache, tibble(
      plss_key = s$plss_key,
      div_type = if (r$status == "ok") r$div_type else "NONE",
      xmin = if (r$status == "ok") r$bbox[["xmin"]] else NA_real_,
      ymin = if (r$status == "ok") r$bbox[["ymin"]] else NA_real_,
      xmax = if (r$status == "ok") r$bbox[["xmax"]] else NA_real_,
      ymax = if (r$status == "ok") r$bbox[["ymax"]] else NA_real_,
      fetched = Sys.Date()))
    if (i %% 25 == 0 || i == nrow(to_get)) {
      message("  ", i, " / ", nrow(to_get), " queried")
      write_csv(own_cache, OWN_CACHE_FILE)
    }
    Sys.sleep(PAUSE_S)
  }
  write_csv(own_cache |> arrange(plss_key), OWN_CACHE_FILE)
  cache <- bind_rows(own_cache, anti_join(app_cache, own_cache, by = "plss_key"))
}

# ==============================================================================
# STEP 3 — Place each right's point of withdrawal
# ==============================================================================

wr <- wr |> left_join(cache |> select(-fetched), by = "plss_key")

pts <- mapply(function(x0, y0, x1, y1, q, qq) {
  if (is.na(x0)) return(c(NA_real_, NA_real_))
  qq_point(x0, y0, x1, y1, q, qq)
}, wr$xmin, wr$ymin, wr$xmax, wr$ymax, wr$Q, wr$QQ)
if (nrow(wr) == 0) pts <- matrix(numeric(0), nrow = 2)

wr <- wr |>
  mutate(lon = pts[1, ], lat = pts[2, ],
         place_status = case_when(
           !is.na(lat)                                  ~ "Placed",
           is.na(TRS) | str_trim(TRS) == ""             ~ "No TRS in WRTS",
           is.na(plss_key)                              ~ "TRS could not be read",
           plss_key %in% to_get$plss_key & QUICK_PASS   ~ "Section not looked up (quick pass)",
           TRUE                                         ~ "No BLM section match"))

# ==============================================================================
# STEP 4 — WRIA / county checks (same logic as prepare_app_data.R)
# ==============================================================================

bnd <- readRDS(BOUNDARIES_FILE)
if (is.null(bnd$wria) || is.null(bnd$county)) stop("data/boundaries.rds lacks WRIA or county polygons")

wria <- bnd$wria |> st_transform(5070) |> st_make_valid() |>
  mutate(poly_wria = suppressWarnings(as.integer(WRIA))) |>
  filter(!is.na(poly_wria)) |>
  group_by(poly_wria) |> summarise(wria_display = first(wria_display), .groups = "drop")
cnty <- bnd$county |> st_transform(5070) |> st_make_valid() |>
  mutate(poly_county = str_remove(NAME, regex("\\s+County$", ignore_case = TRUE))) |>
  group_by(poly_county) |> summarise(.groups = "drop")

norm_county <- function(x) {
  str_to_lower(str_squish(str_remove(x, regex("\\s+county$", ignore_case = TRUE))))
}
first_hit <- function(hits, values) {
  vapply(hits, function(i) if (length(i)) as.character(values[i[1]]) else NA_character_,
         character(1))
}

placed <- wr |>
  filter(place_status == "Placed") |>
  mutate(wria_num = suppressWarnings(as.integer(WRIA))) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(5070)

message("Checking ", nrow(placed), " points against WRIA and county polygons ...")
placed$wria_at_point   <- suppressWarnings(as.integer(
  first_hit(st_intersects(placed, wria), wria$poly_wria)))
placed$county_at_point <- first_hit(st_intersects(placed, cnty), cnty$poly_county)

dist_to <- function(idx, polys) {
  out <- rep(NA_real_, nrow(placed))
  ok  <- !is.na(idx)
  if (any(ok)) out[ok] <- as.numeric(st_distance(placed[ok, ], polys[idx[ok], ],
                                                 by_element = TRUE)) / 1609.344
  round(out, 2)
}
i_w <- match(placed$wria_num, wria$poly_wria)
i_c <- match(norm_county(placed$County), str_to_lower(cnty$poly_county))
placed$mi_outside_wria   <- dist_to(i_w, wria)
placed$mi_outside_county <- dist_to(i_c, cnty)

wria_label <- function(n) {
  lbl <- wria$wria_display[match(n, wria$poly_wria)]
  if_else(is.na(n), NA_character_, coalesce(lbl, paste("WRIA", n)))
}

placed <- placed |>
  mutate(
    wria_issue = case_when(
      is.na(wria_num)                  ~ "WRIA not recorded in WRTS",
      is.na(i_w)                       ~ "Recorded WRIA not recognized",
      mi_outside_wria > CHECK_TOL_MI   ~ "Outside recorded WRIA",
      TRUE                             ~ NA_character_),
    county_issue = case_when(
      is.na(County) | str_trim(County) == "" ~ "County not recorded in WRTS",
      is.na(i_c)                       ~ "Recorded county not recognized",
      mi_outside_county > CHECK_TOL_MI ~ "Outside recorded county",
      TRUE                             ~ NA_character_),
    out_w = str_detect(coalesce(wria_issue, ""), "^Outside"),
    out_c = str_detect(coalesce(county_issue, ""), "^Outside"),
    likely_cause = case_when(
      out_w & out_c                    ~ "Location likely wrong (check the TRS)",
      out_c & is.na(wria_issue)        ~ "County entry in WRTS likely wrong (point is in the recorded WRIA)",
      out_w & is.na(county_issue)      ~ "WRIA entry in WRTS, or the TRS, is wrong",
      out_w | out_c                    ~ "Check the WRIA/county entries in WRTS and the TRS",
      !is.na(wria_issue) | !is.na(county_issue) ~ "WRIA/county missing or unrecognized in WRTS",
      TRUE                             ~ NA_character_),
    issue = case_when(
      !is.na(wria_issue) & !is.na(county_issue) ~ paste0(wria_issue, "; ", county_issue),
      !is.na(wria_issue)                        ~ wria_issue,
      !is.na(county_issue)                      ~ county_issue,
      TRUE                                      ~ NA_character_),
    flagged = !is.na(issue)
  )

# ==============================================================================
# STEP 5 — Outputs
# ==============================================================================

stamp <- format(Sys.Date(), "%Y%m%d")

flagged <- placed |>
  st_drop_geometry() |>
  filter(flagged) |>
  mutate(sort_mi = pmax(coalesce(mi_outside_wria, 0), coalesce(mi_outside_county, 0))) |>
  arrange(desc(sort_mi), `Record Document Number`) |>
  transmute(
    Issue = issue, `Likely cause` = likely_cause,
    `Record Document Number`, `WR Doc ID`, Phase, Stage,
    `Person or Organization`,
    `WRIA in WRTS` = wria_label(wria_num), `WRIA at point` = wria_label(wria_at_point),
    `Miles outside WRIA` = mi_outside_wria,
    `County in WRTS` = County, `County at point` = county_at_point,
    `Miles outside county` = mi_outside_county,
    TRS, Q, QQ, lon = round(lon, 6), lat = round(lat, 6))

phase_summary <- wr |>
  count(Phase, name = "rights") |>
  left_join(placed |> st_drop_geometry() |>
              group_by(Phase) |>
              summarise(placed = n(),
                        outside_wria   = sum(out_w),
                        outside_county = sum(out_c),
                        outside_either = sum(out_w | out_c),
                        wria_or_county_missing = sum(flagged & !(out_w | out_c)),
                        .groups = "drop"),
            by = "Phase") |>
  mutate(across(where(is.numeric), ~ coalesce(.x, 0L)),
         pct_outside_either = round(100 * outside_either / pmax(placed, 1), 2),
         pct_flagged = round(100 * (outside_either + wria_or_county_missing) / pmax(placed, 1), 2)) |>
  arrange(desc(rights))
phase_summary <- bind_rows(
  phase_summary,
  phase_summary |> summarise(Phase = "ALL", across(c(rights, placed, outside_wria, outside_county,
                                                     outside_either, wria_or_county_missing), sum)) |>
    mutate(pct_outside_either = round(100 * outside_either / pmax(placed, 1), 2),
           pct_flagged = round(100 * (outside_either + wria_or_county_missing) / pmax(placed, 1), 2)))

out_flag  <- file.path(STATEWIDE_DIR, paste0("statewide_location_checks_", stamp, ".csv"))
out_phase <- file.path(STATEWIDE_DIR, paste0("statewide_summary_by_phase_", stamp, ".csv"))
out_gpkg  <- file.path(STATEWIDE_DIR, paste0("statewide_points_", stamp, ".gpkg"))

write_excel_csv(flagged, out_flag, na = "")
write_excel_csv(phase_summary, out_phase, na = "")
st_write(placed |>
           st_transform(4326) |>
           transmute(doc_number = `Record Document Number`, wr_doc_id = `WR Doc ID`,
                     phase = Phase, wria = wria_num, county = County, trs = TRS,
                     wria_at_point, county_at_point, mi_outside_wria, mi_outside_county,
                     flagged, issue, likely_cause),
         out_gpkg, layer = "points", delete_dsn = TRUE, quiet = TRUE)

# ==============================================================================
# STEP 6 — Summary
# ==============================================================================

tot <- phase_summary |> filter(Phase == "ALL")
cat("\n============ STATEWIDE LOCATION CHECK ============\n")
cat("Export                      :", basename(in_file), "\n")
cat("Mode                        :", if (QUICK_PASS) "QUICK PASS (cached sections only)" else "COMPLETE", "\n")
cat("Active rights               :", nrow(wr), "\n")
cat("Points placed               :", nrow(placed),
    sprintf("(%.1f%%)", 100 * nrow(placed) / max(nrow(wr), 1)), "\n")
print(table(wr$place_status))
cat("Tolerance                   :", CHECK_TOL_MI, "mi\n")
cat("Outside recorded WRIA       :", tot$outside_wria, "\n")
cat("Outside recorded county     :", tot$outside_county, "\n")
cat("Outside either              :", tot$outside_either,
    sprintf("(%.2f%% of placed points)", tot$pct_outside_either), "\n")
cat("WRIA/county missing in WRTS :", tot$wria_or_county_missing, "\n")
cat("Likely cause:\n"); print(table(flagged$`Likely cause`))
cat("BLM requests that errored   :", n_err, if (n_err > 0) " (run again to retry)" else "", "\n")
cat("By phase                    : see", basename(out_phase), "\n")
cat("Wrote                       :", basename(out_flag), "|", basename(out_gpkg), "\n")
cat("==================================================\n")
