# 03_build_national_wac.R
#
# Builds NATIONWIDE tract-level commuter totals (all 50 states + DC) from
# LODES8 WAC (Workplace Area Characteristics) files, with the same SI01/
# SI02/SI03 industry breakdown used in the MD-only totals map.
#
# WAC is workplace-side only, so one file per state x year x job-type
# covers everything -- no main/aux/neighbor-state combining needed (unlike
# the OD-based flow map / MD totals build).
#
# SI grouping (verified 2026-07-17 against known-correct MD OD totals,
# confirmed via LODES tech doc -- NOTE Utilities/CNS03 is in SI02, not
# SI01, despite naively looking like a "goods producing" sector):
#   SI01 (Goods Producing)            = CNS01+CNS02+CNS04+CNS05
#     (Ag/Forestry/Fish/Hunt, Mining/Quarrying/Oil/Gas, Construction, Mfg)
#   SI02 (Trade, Transport, Utilities) = CNS03+CNS06+CNS07+CNS08
#     (Utilities, Wholesale Trade, Retail Trade, Transportation/Warehousing)
#   SI03 (All Other Services)          = CNS09 through CNS20 (remaining 12)
#
# Per user instruction: raw per-state csv.gz files are downloaded to a temp
# path, aggregated immediately, then DELETED -- no nationwide microdata is
# retained on disk. Only the small tract-level aggregate output persists.
# The script itself is fully replicable: re-running it reproduces the
# aggregates from scratch by re-downloading from the Census LEHD server.
#
# Output: data/national/tract_ids.json  -- ordered array of all GEOIDs seen
#         data/national/totals_YYYY.json -- one file per year, array-per-
#           tract in the SAME order as tract_ids.json:
#           [[total, SI01, SI02, SI03], ...]  (0000 if no data that tract/yr)
#         This compact array format (vs. repeating GEOID keys 85,000 times
#         x 22 years) keeps per-year fetch size reasonable for the client.

suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/krumh/Claude/lodes_map")

STATES <- c(
  "al","ak","az","ar","ca","co","ct","de","fl","ga",
  "hi","id","il","in","ia","ks","ky","la","me","md",
  "ma","mi","mn","ms","mo","mt","ne","nv","nh","nj",
  "nm","ny","nc","nd","oh","ok","or","pa","ri","sc",
  "sd","tn","tx","ut","vt","va","wa","wv","wi","wy","dc"
)
YEARS <- 2002:2023

TMP_DIR <- "data/_tmp_wac"
OUT_DIR <- "data/national"
dir.create(TMP_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

LOG_PATH <- file.path(OUT_DIR, "build_log.csv")

download_and_aggregate <- function(state, year, jt) {
  url <- sprintf("https://lehd.ces.census.gov/data/lodes/LODES8/%s/wac/%s_wac_S000_%s_%d.csv.gz",
                  state, state, jt, year)
  dest <- file.path(TMP_DIR, sprintf("%s_wac_%s_%d.csv.gz", state, jt, year))

  ok <- tryCatch({
    utils::download.file(url, dest, quiet = TRUE, mode = "wb")
    TRUE
  }, error = function(e) FALSE)

  if (!ok || !file.exists(dest) || file.size(dest) < 50) {
    if (file.exists(dest)) file.remove(dest)
    return(NULL)
  }

  df <- tryCatch({
    read_csv(dest,
      col_types = cols(w_geocode = "c",
                        CNS01="i",CNS02="i",CNS03="i",CNS04="i",CNS05="i",
                        CNS06="i",CNS07="i",CNS08="i",CNS09="i",CNS10="i",
                        CNS11="i",CNS12="i",CNS13="i",CNS14="i",CNS15="i",
                        CNS16="i",CNS17="i",CNS18="i",CNS19="i",CNS20="i",
                        .default = col_skip()),
      show_col_types = FALSE)
  }, error = function(e) NULL)

  file.remove(dest)  # delete raw microdata immediately -- never retained

  if (is.null(df) || nrow(df) == 0) return(NULL)

  df %>%
    mutate(w_tract = substr(w_geocode, 1, 11)) %>%
    group_by(w_tract) %>%
    summarize(
      total = sum(CNS01+CNS02+CNS03+CNS04+CNS05+CNS06+CNS07+CNS08+CNS09+CNS10+
                  CNS11+CNS12+CNS13+CNS14+CNS15+CNS16+CNS17+CNS18+CNS19+CNS20),
      SI01  = sum(CNS01+CNS02+CNS04+CNS05),
      SI02  = sum(CNS03+CNS06+CNS07+CNS08),
      SI03  = sum(CNS09+CNS10+CNS11+CNS12+CNS13+CNS14+CNS15+CNS16+CNS17+CNS18+CNS19+CNS20),
      .groups = "drop"
    )
}

log_rows <- list()
all_years <- setNames(vector("list", length(YEARS)), as.character(YEARS))

for (yr in YEARS) {
  yr_chr <- as.character(yr)
  message("=== Year ", yr, " ===")
  yr_parts <- list()

  for (st in STATES) {
    jt00 <- download_and_aggregate(st, yr, "JT00")
    jt04 <- if (yr >= 2010) download_and_aggregate(st, yr, "JT04") else NULL

    combined <- bind_rows(jt00, jt04)
    if (!is.null(combined) && nrow(combined) > 0) {
      combined <- combined %>%
        group_by(w_tract) %>%
        summarize(total = sum(total), SI01 = sum(SI01), SI02 = sum(SI02), SI03 = sum(SI03),
                  .groups = "drop")
      yr_parts[[st]] <- combined
      log_rows[[length(log_rows) + 1]] <- tibble(state = st, year = yr, status = "ok",
                                                    n_tracts = nrow(combined))
    } else {
      log_rows[[length(log_rows) + 1]] <- tibble(state = st, year = yr, status = "missing",
                                                    n_tracts = 0L)
    }
  }

  if (length(yr_parts) > 0) {
    all_years[[yr_chr]] <- bind_rows(yr_parts)
    message(yr, ": ", length(yr_parts), " states, ",
            nrow(all_years[[yr_chr]]), " tracts, total commuters = ",
            format(sum(all_years[[yr_chr]]$total), big.mark = ","))
  } else {
    message(yr, ": no states returned data")
  }

  # write log incrementally so progress survives if the run is interrupted
  write_csv(bind_rows(log_rows), LOG_PATH)
}

# ── Build shared tract-ID ordering across all years ─────────────────────
tract_ids <- sort(unique(unlist(lapply(all_years, function(d) if (!is.null(d)) d$w_tract else character(0)))))
writeLines(jsonlite::toJSON(tract_ids), file.path(OUT_DIR, "tract_ids.json"))
message("\nTotal distinct tracts across all years: ", length(tract_ids))

# ── Write one compact array file per year ────────────────────────────────
for (yr in YEARS) {
  yr_chr <- as.character(yr)
  d <- all_years[[yr_chr]]
  if (is.null(d)) d <- tibble(w_tract = character(), total = integer(),
                                SI01 = integer(), SI02 = integer(), SI03 = integer())
  lookup <- d %>% select(w_tract, total, SI01, SI02, SI03)
  m <- lookup[match(tract_ids, lookup$w_tract), c("total","SI01","SI02","SI03")]
  m[is.na(m)] <- 0L
  arr <- lapply(seq_len(nrow(m)), function(i) as.integer(m[i, ]))
  out_path <- file.path(OUT_DIR, sprintf("totals_%d.json", yr))
  jsonlite::write_json(arr, out_path, auto_unbox = TRUE)
}

sizes <- file.info(list.files(OUT_DIR, pattern = "totals_.*\\.json", full.names = TRUE))$size
cat("\nWrote", length(YEARS), "yearly files to", OUT_DIR, "\n")
cat("Per-year file size: min", round(min(sizes)/1024), "KB, max", round(max(sizes)/1024),
    "KB, mean", round(mean(sizes)/1024), "KB\n")

unlink(TMP_DIR, recursive = TRUE)
cat("Temp download dir removed -- no raw microdata retained.\n")
