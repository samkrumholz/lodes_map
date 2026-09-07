# 08_build_missing_years.R
#
# Census's LODES8 WAC releases aren't uniform across states -- some
# state-years are genuinely absent from the source (confirmed by direct
# HTTP check against lehd.ces.census.gov, not a fetch bug on our end).
# 03_build_national_wac.R already logs every state-year fetch outcome to
# data/national/build_log.csv ("ok"/"missing"), and the frontend already
# treats an all-zero tract row as "no data" (rowFor() in explorer.html) --
# so a state with no data for a year already renders as gray, not as a
# misleading zero.
#
# What's missing is *why*. A tract-by-tract "No data" tooltip doesn't tell
# a user that all of Michigan is gray because Census hasn't released 2022-23
# yet, as opposed to, say, a rendering bug. This script distills build_log.csv
# into a small state -> missing-years lookup the frontend can use to show
# that explanation directly (banner when the selected year has any gaps,
# plus an explicit note in the click panel for tracts in an affected state).

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(jsonlite)
  library(tigris)
})
setwd("C:/Users/krumh/Claude/lodes_map")

log <- read_csv("data/national/build_log.csv", show_col_types = FALSE)
missing <- log %>% filter(status == "missing")

fips <- fips_codes %>%
  distinct(state, state_code, state_name) %>%
  mutate(state = tolower(state))

out <- missing %>%
  left_join(fips, by = c("state" = "state")) %>%
  group_by(state_code, state, state_name) %>%
  summarise(years = list(sort(year)), .groups = "drop")

result <- setNames(
  lapply(seq_len(nrow(out)), function(i) list(
    abbr = toupper(out$state[i]),
    name = out$state_name[i],
    years = I(out$years[[i]])  # I() keeps single-year states (NH) as a 1-element array, not a bare scalar
  )),
  out$state_code
)

write_json(result, "data/national/missing_state_years.json", auto_unbox = TRUE)
message("Wrote data/national/missing_state_years.json (", length(result), " states with gaps)")
for (i in seq_len(nrow(out))) {
  message(sprintf("  %s (%s): %s", out$state_name[i], toupper(out$state[i]),
                   paste(out$years[[i]], collapse = ", ")))
}
