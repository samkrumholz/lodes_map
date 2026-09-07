# 07_build_boundaries.R
#
# County and municipal (Census "place") boundary overlays for the map, nationwide.
# These are reference lines only (no data joined) -- drawn on top of the tract
# choropleth/flow layers so the user can see county and city/town limits.
#
# Counties: single national cartographic boundary file (tigris::counties() with
# no state argument pulls the whole US in one call -- unlike tracts/places, which
# are only available per-state).
# Places (municipal boundaries): incorporated cities/towns + census-designated
# places. No national bulk file, so looped per state like 04_build_national_geo.R.
# Much larger feature count (~29,000 nationwide) than counties (~3,222), so kept
# as a separate, more heavily simplified file the frontend lazy-loads only if the
# user turns it on.

suppressPackageStartupMessages({
  library(tigris)
  library(sf)
  library(dplyr)
})
options(tigris_use_cache = TRUE)
setwd("C:/Users/krumh/Claude/lodes_map")

STATE_FIPS <- c(
  "01","02","04","05","06","08","09","10","12","13",
  "15","16","17","18","19","20","21","22","23","24",
  "25","26","27","28","29","30","31","32","33","34",
  "35","36","37","38","39","40","41","42","44","45",
  "46","47","48","49","50","51","53","54","55","56","11"
)

# --- counties: one national pull ---

message("Downloading national county cartographic boundaries...")
us_counties <- counties(cb = TRUE, year = 2020, progress_bar = FALSE) %>%
  select(GEOID, NAME) %>%
  st_transform(4326)
message("Total counties: ", nrow(us_counties))

counties_simple <- rmapshaper::ms_simplify(us_counties, keep = 0.08, keep_shapes = TRUE)
st_write(counties_simple, "data/national/county_boundaries.geojson", delete_dsn = TRUE, quiet = TRUE)
sz <- round(file.size("data/national/county_boundaries.geojson") / 1024 / 1024, 1)
message("Wrote data/national/county_boundaries.geojson (", sz, " MB)")

# --- places (municipal boundaries): per-state loop ---

message("\nDownloading place boundaries for ", length(STATE_FIPS), " states+DC...")
all_places <- list()
for (st in STATE_FIPS) {
  message("  ", st)
  p <- tryCatch(
    places(state = st, cb = TRUE, year = 2020, progress_bar = FALSE),
    error = function(e) { message("    FAILED: ", conditionMessage(e)); NULL }
  )
  if (!is.null(p)) all_places[[st]] <- p
}

us_places <- bind_rows(all_places) %>%
  select(GEOID, NAME) %>%
  st_transform(4326)
message("Total places: ", nrow(us_places))

message("Simplifying (places have far more features than counties, so kept coarser)...")
places_simple <- rmapshaper::ms_simplify(us_places, keep = 0.03, keep_shapes = TRUE)
st_write(places_simple, "data/national/place_boundaries.geojson", delete_dsn = TRUE, quiet = TRUE)
sz <- round(file.size("data/national/place_boundaries.geojson") / 1024 / 1024, 1)
message("Wrote data/national/place_boundaries.geojson (", sz, " MB)")
