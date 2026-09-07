# 10_build_nofed.R
#
# Federal-jobs-excluded companion to totals_YYYY.json / pctile_YYYY.json,
# for years 2010-2023 only. 2002-2009 already exclude federal jobs -- JT04
# (the federal-jobs supplement) doesn't exist in LODES before 2010, so those
# years' existing totals_YYYY.json/pctile_YYYY.json ARE already JT00-only.
# The client (explorer.html) falls back to those same files directly for
# pre-2010 years when the "Exclude federal jobs" toggle is on.
#
# Re-downloads JT00 WAC files only (no JT04) for 2010-2023, so a user can
# compare e.g. 2003 vs 2023 without JT04's 2010 introduction reading as
# spurious growth, especially near federal hubs (military bases, agency
# offices) -- same purpose as the existing "spans 2010" compare-mode warning,
# but lets the user actually remove the discontinuity instead of just being
# warned about it. Same delete-after-aggregate policy as
# 03_build_national_wac.R -- no nationwide microdata retained on disk.
#
# Percentile-within-metro for these federal-excluded totals reuses the
# existing tract -> CBSA assignment from data/national/tract_cbsa.json
# (09_build_metro_percentile.R) -- metro boundaries don't depend on whether
# federal jobs are included.

suppressPackageStartupMessages({
  library(tidyverse)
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
YEARS <- 2010:2023

TMP_DIR <- "data/_tmp_wac_nofed"
OUT_DIR <- "data/national"
dir.create(TMP_DIR, showWarnings = FALSE, recursive = TRUE)

tract_ids <- fromJSON(file.path(OUT_DIR, "tract_ids.json"))
n_tracts <- length(tract_ids)
message("Tracts: ", n_tracts)

cbsa_raw <- fromJSON(file.path(OUT_DIR, "tract_cbsa.json"), simplifyVector = FALSE)
cbsa_id_by_tract <- vapply(cbsa_raw, function(x) if (is.null(x)) NA_character_ else x, character(1))
stopifnot(length(cbsa_id_by_tract) == n_tracts)

download_and_aggregate_jt00 <- function(state, year) {
  url <- sprintf("https://lehd.ces.census.gov/data/lodes/LODES8/%s/wac/%s_wac_S000_JT00_%d.csv.gz",
                  state, state, year)
  dest <- file.path(TMP_DIR, sprintf("%s_wac_JT00_%d.csv.gz", state, year))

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

pctile_rank <- function(x) {
  r <- rep(NA_real_, length(x))
  if (length(x) > 1) r[] <- (rank(x, ties.method = "average") - 1) / (length(x) - 1) * 100
  else if (length(x) == 1) r[] <- 50
  r
}

for (yr in YEARS) {
  message("=== Year ", yr, " (JT00 only, federal excluded) ===")
  yr_parts <- list()
  for (st in STATES) {
    d <- download_and_aggregate_jt00(st, yr)
    if (!is.null(d)) yr_parts[[st]] <- d
  }
  d_all <- if (length(yr_parts) > 0) bind_rows(yr_parts) else
    tibble(w_tract = character(), total = integer(), SI01 = integer(), SI02 = integer(), SI03 = integer())

  m <- d_all[match(tract_ids, d_all$w_tract), c("total","SI01","SI02","SI03")]
  m[is.na(m)] <- 0L
  mat <- as.matrix(m)

  arr <- lapply(seq_len(nrow(mat)), function(i) as.integer(mat[i, ]))
  write_json(arr, sprintf("data/national/totals_nofed_%d.json", yr), auto_unbox = TRUE)

  has_data <- !(mat[,1]==0 & mat[,2]==0 & mat[,3]==0 & mat[,4]==0)
  in_pool  <- has_data & !is.na(cbsa_id_by_tract)
  out <- matrix(NA_real_, nrow = n_tracts, ncol = 4)
  if (any(in_pool)) {
    grp <- cbsa_id_by_tract[in_pool]
    for (col in 1:4) out[in_pool, col] <- ave(mat[in_pool, col], grp, FUN = pctile_rank)
  }
  out <- round(out, 1)
  out_list <- lapply(seq_len(n_tracts), function(i) unname(out[i, ]))
  write_json(out_list, sprintf("data/national/pctile_nofed_%d.json", yr), auto_unbox = TRUE, na = "null")

  message("  ", yr, ": ", sum(has_data), " tracts w/ data, ", sum(in_pool),
          " scored for percentile, total commuters = ", format(sum(mat[,1]), big.mark = ","))
}

unlink(TMP_DIR, recursive = TRUE)
message("\nAll done. No-fed totals + percentile files written for ", length(YEARS), " years (2010-2023).")
