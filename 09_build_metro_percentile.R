# 09_build_metro_percentile.R
#
# TOTALS MODE "percentile within metro" toggle: for each work tract, rank its
# commuter count against every other tract in the SAME 2020 CBSA (metro area
# only, LSAD "M1" -- micro areas excluded), same convention as white_map's
# 07_metro_percentile.R. Produces, per year, a percentile (0-100) for the
# tract's total commuters and for each SI01/SI02/SI03 industry subset, so the
# existing Industry toggle keeps working under the percentile metric too.
#
# Tract-to-metro assignment is fixed at 2020 CBSA boundaries and applied to
# every year 2002-2023 (same tract geometry already used for all years) --
# consistent with how the rest of the national build treats tract geography
# as fixed to the 2020 vintage.
#
# A tract is "no data" for percentile purposes under the exact same rule
# already used client-side (rowFor() in explorer.html): a missing row or a
# literal all-zero row. Such tracts are excluded from their metro's ranking
# pool entirely (not given a rank of 0), and rural/non-metro tracts get NA
# regardless of whether they have LODES data.

suppressPackageStartupMessages({
  library(tigris)
  library(sf)
  library(dplyr)
  library(jsonlite)
})
options(tigris_use_cache = TRUE)
sf_use_s2(FALSE)
setwd("C:/Users/krumh/Claude/lodes_map")

tract_ids <- fromJSON("data/national/tract_ids.json")
n_tracts  <- length(tract_ids)
message("Tracts: ", n_tracts)

# ── Assign each tract to a 2020 metro CBSA via centroid join ────────────────
message("Downloading 2020 CBSA boundaries...")
cbsa <- core_based_statistical_areas(cb = TRUE, year = 2020, progress_bar = FALSE) %>%
  st_transform(4326)
metro <- cbsa %>% filter(LSAD == "M1") %>% select(cbsa_id = GEOID, cbsa_name = NAME)
message("  ", nrow(metro), " metropolitan statistical areas (micro areas excluded)")

message("Reading national tract geometry...")
geo <- st_read("data/national/census_tracts_national.geojson", quiet = TRUE) %>%
  st_transform(4326)
cent <- st_sf(GEOID = geo$GEOID, geometry = suppressWarnings(st_centroid(st_geometry(geo))))

message("Joining tract centroids to metro polygons...")
hit <- st_join(cent, metro, join = st_within) %>% st_drop_geometry()

# Align to tract_ids.json order explicitly -- geometry file order isn't
# guaranteed to match the WAC-derived tract_ids order.
idx <- match(tract_ids, hit$GEOID)
cbsa_id_by_tract <- hit$cbsa_id[idx]
n_in_metro <- sum(!is.na(cbsa_id_by_tract))
message("  ", n_in_metro, " / ", n_tracts, " tracts fall inside a metro area")

write_json(as.list(cbsa_id_by_tract), "data/national/tract_cbsa.json",
           auto_unbox = TRUE, na = "null")
message("Wrote data/national/tract_cbsa.json")

cbsa_names <- metro %>% st_drop_geometry() %>% distinct(cbsa_id, cbsa_name)
name_lookup <- setNames(as.list(cbsa_names$cbsa_name), cbsa_names$cbsa_id)
write_json(name_lookup, "data/national/cbsa_names.json", auto_unbox = TRUE)
message("Wrote data/national/cbsa_names.json (", length(name_lookup), " metros)")

# ── Metro boundary overlay (optional reference layer, mirrors county/place) ─
message("Simplifying metro boundaries for the reference-boundaries overlay...")
metro_simple <- rmapshaper::ms_simplify(metro, keep = 0.08, keep_shapes = TRUE)
st_write(metro_simple, "data/national/cbsa_boundaries.geojson", delete_dsn = TRUE, quiet = TRUE)
sz <- round(file.size("data/national/cbsa_boundaries.geojson") / 1024 / 1024, 1)
message("Wrote data/national/cbsa_boundaries.geojson (", sz, " MB)")

# ── Per-year percentile-within-metro ─────────────────────────────────────────
pctile_rank <- function(x) {
  r <- rep(NA_real_, length(x))
  if (length(x) > 1) r[] <- (rank(x, ties.method = "average") - 1) / (length(x) - 1) * 100
  else if (length(x) == 1) r[] <- 50
  r
}

years <- 2002:2023
for (yr in years) {
  src <- sprintf("data/national/totals_%d.json", yr)
  if (!file.exists(src)) { message("  skip ", yr, " (missing ", src, ")"); next }
  rows <- fromJSON(src)  # n_tracts x 4 matrix: total, SI01, SI02, SI03

  has_data <- !(rows[,1] == 0 & rows[,2] == 0 & rows[,3] == 0 & rows[,4] == 0)
  in_pool  <- has_data & !is.na(cbsa_id_by_tract)

  out <- matrix(NA_real_, nrow = n_tracts, ncol = 4)
  grp <- cbsa_id_by_tract[in_pool]
  if (any(in_pool)) {
    for (col in 1:4) {
      out[in_pool, col] <- ave(rows[in_pool, col], grp, FUN = pctile_rank)
    }
  }
  out <- round(out, 1)

  out_list <- lapply(seq_len(n_tracts), function(i) unname(out[i, ]))
  write_json(out_list, sprintf("data/national/pctile_%d.json", yr), auto_unbox = TRUE, na = "null")
  message("  ", yr, ": ", sum(in_pool), " tracts scored across ", length(unique(grp)), " metros")
}

message("\nAll done.")
