# 04_build_national_geo.R
#
# Pulls nationwide 2020 census tract boundaries (50 states + DC) for the
# national totals map, using Census cartographic boundary files (cb=TRUE,
# generalized, much smaller than TIGER/Line) and aggressive simplification
# for web performance at national scale.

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

message("Downloading cartographic boundary tracts for ", length(STATE_FIPS), " states+DC...")
all_tracts <- list()
for (st in STATE_FIPS) {
  message("  ", st)
  t <- tryCatch(
    tracts(state = st, cb = TRUE, year = 2020, progress_bar = FALSE),
    error = function(e) { message("    FAILED: ", conditionMessage(e)); NULL }
  )
  if (!is.null(t)) all_tracts[[st]] <- t
}

national <- bind_rows(all_tracts) %>%
  select(GEOID, geometry) %>%
  st_transform(4326)

message("Total tracts: ", nrow(national))

message("Simplifying...")
national_simple <- rmapshaper::ms_simplify(national, keep = 0.03, keep_shapes = TRUE)

st_write(national_simple, "data/national/census_tracts_national.geojson", delete_dsn = TRUE)
sz <- round(file.size("data/national/census_tracts_national.geojson") / 1024 / 1024, 1)
cat("\nWrote data/national/census_tracts_national.geojson (", sz, "MB )\n")
