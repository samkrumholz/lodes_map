# TRI facility opening/closing candidates by census tract -- nationwide.
#
# Source: EPA Envirofacts efservice API, tri_facility joined to tri_reporting_form
# (one row per facility x chemical x reporting year). We collapse to one row per
# facility with first/last reporting year plus EPA's own fac_closed_ind flag, then
# spatially join facility lat/lon to the nationwide census tract polygons built by
# 04_build_national_geo.R (data/national/census_tracts_national.geojson -- the
# complete 84,122-tract file, NOT data/census_tracts.geojson, which is an OD-flow
# byproduct that only covers tracts connected to the Baltimore metro network and is
# missing ~29% of tracts nationwide, e.g. all of Connecticut).
#
# Caveat (told to user directly): TRI only covers facilities that exceed a chemical
# release threshold in a given year, so "last_year < data max" conflates real closure
# with merely dropping below threshold, and TRI is a weak signal for openings (a
# facility can operate for years before first crossing the reporting threshold).
# fac_closed_ind is EPA's own direct flag and is the strongest signal available here;
# first/last year are presented as candidates, not confirmed events.
#
# Output is split one file per state (data/tri/<ST>.json) rather than one national
# blob, so the frontend can lazy-load just the state of whichever tract was clicked
# instead of preloading a multi-state dataset up front.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(sf)
  library(jsonlite)
})
setwd("C:/Users/krumh/Claude/lodes_map")

STATES <- c(
  "al","ak","az","ar","ca","co","ct","de","fl","ga",
  "hi","id","il","in","ia","ks","ky","la","me","md",
  "ma","mi","mn","ms","mo","mt","ne","nv","nh","nj",
  "nm","ny","nc","nd","oh","ok","or","pa","ri","sc",
  "sd","tn","tx","ut","vt","va","wa","wv","wi","wy","dc"
)
chunk_size <- 50000

RAW_DIR <- "data/tri_raw"
OUT_DIR <- "data/tri"
dir.create(RAW_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

fetch_state <- function(st_upper) {
  base <- sprintf("https://data.epa.gov/efservice/tri_facility/state_abbr/%s/tri_reporting_form/rows/", st_upper)
  out <- list()
  start <- 0
  repeat {
    end <- start + chunk_size - 1
    url <- sprintf("%s%d:%d/CSV", base, start, end)
    df <- tryCatch(
      read_csv(url, col_types = cols(.default = "c"), progress = FALSE),
      error = function(e) NULL
    )
    if (is.null(df) || nrow(df) == 0) break
    out[[length(out) + 1]] <- df
    message(sprintf("  %s: rows %d-%d (%d fetched)", st_upper, start, end, nrow(df)))
    if (nrow(df) < chunk_size) break
    start <- start + chunk_size
  }
  if (length(out) == 0) return(tibble())
  bind_rows(out)
}

# --- fetch (or reuse cached) raw data, one file per state so a failed run resumes ---

for (st in STATES) {
  raw_path <- file.path(RAW_DIR, sprintf("%s.rds", st))
  if (file.exists(raw_path)) {
    message(sprintf("%s: cached", st))
    next
  }
  message(sprintf("%s: fetching...", st))
  df <- fetch_state(toupper(st))
  saveRDS(df, raw_path)
  message(sprintf("%s: %d rows", st, nrow(df)))
}

# --- collapse chemical/year rows to one row per facility, per state ---

tracts <- st_read("data/national/census_tracts_national.geojson", quiet = TRUE)

all_years <- c()
state_summary <- list()

for (st in STATES) {
  raw <- readRDS(file.path(RAW_DIR, sprintf("%s.rds", st)))
  if (nrow(raw) == 0) {
    state_summary[[st]] <- tibble(state = st, n_raw = 0, n_facilities = 0, n_matched = 0)
    next
  }

  # fac_latitude/fac_longitude are DDMMSS-encoded (e.g. 385530 = 38 55'30"), NOT
  # decimal degrees. pref_latitude/pref_longitude are EPA's assigned/preferred
  # coordinates in decimal degrees, but pref_longitude is stored as an unsigned
  # magnitude (no negative sign) even though every US facility is in the western
  # hemisphere -- must negate.
  raw <- raw %>%
    mutate(
      reporting_year = as.integer(reporting_year),
      lat = as.numeric(pref_latitude),
      lon = -abs(as.numeric(pref_longitude))
    )
  all_years <- c(all_years, raw$reporting_year)

  facilities <- raw %>%
    filter(!is.na(lat), !is.na(lon), lat > 15, lat < 72, lon > -180, lon < -60) %>%
    group_by(tri_facility_id) %>%
    summarise(
      facility_name = first(facility_name),
      street_address = first(street_address),
      city_name = first(city_name),
      state_abbr = first(state_abbr),
      fac_closed_ind = first(fac_closed_ind),
      lat = first(lat),
      lon = first(lon),
      first_year = min(reporting_year, na.rm = TRUE),
      last_year = max(reporting_year, na.rm = TRUE),
      n_years_reported = n_distinct(reporting_year),
      .groups = "drop"
    )

  if (nrow(facilities) == 0) {
    state_summary[[st]] <- tibble(state = st, n_raw = nrow(raw), n_facilities = 0, n_matched = 0)
    next
  }

  fac_sf <- st_as_sf(facilities, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  joined <- st_join(fac_sf, tracts["GEOID"], join = st_within)
  joined_df <- as.data.frame(joined) %>% select(-geometry) %>% filter(!is.na(GEOID))

  state_summary[[st]] <- tibble(state = st, n_raw = nrow(raw),
                                  n_facilities = nrow(facilities), n_matched = nrow(joined_df))

  if (nrow(joined_df) == 0) next

  saveRDS(joined_df, file.path(RAW_DIR, sprintf("%s_joined.rds", st)))
  message(sprintf("%s: %d facilities, %d matched to a tract", st, nrow(facilities), nrow(joined_df)))
}

data_min_year <- min(all_years, na.rm = TRUE)
data_max_year <- max(all_years, na.rm = TRUE)
message(sprintf("\nOverall reporting years: %d-%d", data_min_year, data_max_year))

# --- second pass: apply candidate flags (need the overall year range first), export per state ---

for (st in STATES) {
  joined_path <- file.path(RAW_DIR, sprintf("%s_joined.rds", st))
  if (!file.exists(joined_path)) next
  joined_df <- readRDS(joined_path) %>%
    mutate(
      candidate_opening = first_year > data_min_year + 2,
      candidate_closing = (fac_closed_ind == "1") | (last_year < data_max_year - 2)
    )

  by_tract <- joined_df %>%
    group_by(GEOID) %>%
    group_map(~ lapply(seq_len(nrow(.x)), function(i) list(
      facility_name = .x$facility_name[i],
      street_address = .x$street_address[i],
      city_name = .x$city_name[i],
      state_abbr = .x$state_abbr[i],
      first_year = .x$first_year[i],
      last_year = .x$last_year[i],
      n_years_reported = .x$n_years_reported[i],
      closed_flag = .x$fac_closed_ind[i] == "1",
      candidate_opening = .x$candidate_opening[i],
      candidate_closing = .x$candidate_closing[i],
      lat = .x$lat[i],
      lon = .x$lon[i]
    )), .keep = TRUE)
  names(by_tract) <- group_keys(joined_df %>% group_by(GEOID))$GEOID

  write_json(by_tract, file.path(OUT_DIR, sprintf("%s.json", toupper(st))),
             auto_unbox = TRUE, na = "null", pretty = FALSE)
}

write_json(list(data_min_year = data_min_year, data_max_year = data_max_year),
           file.path(OUT_DIR, "meta.json"), auto_unbox = TRUE)

summary_df <- bind_rows(state_summary)
write_csv(summary_df, file.path(OUT_DIR, "build_summary.csv"))
message("\nTotals across all states:")
message(sprintf("  raw rows: %d", sum(summary_df$n_raw)))
message(sprintf("  facilities with coords: %d", sum(summary_df$n_facilities)))
message(sprintf("  matched to a tract: %d", sum(summary_df$n_matched)))
message("Wrote per-state JSON to data/tri/, meta to data/tri/meta.json")
