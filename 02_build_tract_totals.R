# 02_build_tract_totals.R
# Builds a single combined dataset of total commuters INTO each metro work
# tract, by year, with industry-sector breakdown (SI01/SI02/SI03).
#
# Reuses raw LODES files already cached in data/ by 01_process_lodes.R --
# no re-download. Same source combination as od_work_YYYY.json's "_t" field
# (MD main + MD aux [non-MD residents] + JT04 federal equivalents where
# available, 2010+), so totals here should match the existing flow map.
#
# SI01 = Goods Producing industry sectors
# SI02 = Trade, Transportation, and Utilities
# SI03 = All Other Services
#
# Output: data/tract_totals.json
#   { work_tract_GEOID: { "YYYY": {total, SI01, SI02, SI03}, ... }, ... }

suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/krumh/Claude/lodes_map")

METRO_PREFIXES <- c("24003","24005","24013","24025","24027","24510")
YEARS <- 2002:2023

read_od <- function(path) {
  if (!file.exists(path)) return(NULL)
  read_csv(path,
    col_types = cols(w_geocode="c", h_geocode="c", S000="i", SI01="i", SI02="i", SI03="i",
                      .default = col_skip()),
    show_col_types = FALSE)
}

all_years <- list()

for (yr in YEARS) {
  main_od  <- read_od(file.path("data", sprintf("md_od_main_JT00_%d.csv.gz", yr)))
  md_aux   <- read_od(file.path("data", sprintf("md_od_aux_JT00_%d.csv.gz", yr)))
  fed_main <- read_od(file.path("data", sprintf("md_od_main_JT04_%d.csv.gz", yr)))
  fed_aux  <- read_od(file.path("data", sprintf("md_od_aux_JT04_%d.csv.gz", yr)))

  work_raw <- bind_rows(main_od, md_aux, fed_main, fed_aux)
  if (is.null(work_raw) || nrow(work_raw) == 0) {
    message(yr, ": no data, skipping")
    next
  }

  totals <- work_raw %>%
    mutate(w_tract = substr(w_geocode, 1, 11)) %>%
    filter(substr(w_tract, 1, 5) %in% METRO_PREFIXES) %>%
    group_by(w_tract) %>%
    summarize(total = as.integer(sum(S000)),
              SI01  = as.integer(sum(SI01)),
              SI02  = as.integer(sum(SI02)),
              SI03  = as.integer(sum(SI03)), .groups = "drop")

  all_years[[as.character(yr)]] <- totals
  message(yr, ": ", nrow(totals), " work tracts, total commuters = ",
          format(sum(totals$total), big.mark=","),
          " (SI01=", format(sum(totals$SI01), big.mark=","),
          " SI02=", format(sum(totals$SI02), big.mark=","),
          " SI03=", format(sum(totals$SI03), big.mark=","), ")")
}

# ── Reshape to { tract: { year: {total, SI01, SI02, SI03} } } ──────────────
long <- bind_rows(all_years, .id = "year")
tract_ids <- unique(long$w_tract)

out <- setNames(lapply(tract_ids, function(tid) {
  sub <- long %>% filter(w_tract == tid)
  setNames(lapply(seq_len(nrow(sub)), function(i) {
    list(total = sub$total[i], SI01 = sub$SI01[i], SI02 = sub$SI02[i], SI03 = sub$SI03[i])
  }), sub$year)
}), tract_ids)

jsonlite::write_json(out, "data/tract_totals.json", auto_unbox = TRUE)
sz <- round(file.size("data/tract_totals.json") / 1024)
cat("\nWrote data/tract_totals.json (", sz, "KB ) --", length(tract_ids), "work tracts x",
    length(all_years), "years\n")
