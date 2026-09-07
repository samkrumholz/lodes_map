# 01_process_lodes.R
# LODES8 Origin-Destination data, Baltimore metro, 2002-2023.
# Sources combined:
#   JT00 (UI-covered): MD main + neighboring states' aux files (DC, VA, PA, WV, DE, NJ, NY)
#   JT04 (federal civilian): same structure, separate payroll-matched file
#
# JSON output: ALL flows included (n>=1); browser applies display threshold.
# "_t" key = total commuters/workers per tract (sum of all flows).
#
# LODES8 uses 2020 census geography for ALL years (2002-2023).
#
# Outputs:
#   data/od_YYYY.json       — {home_tract: {"_t": N, work_tract: n, ...}}
#   data/od_work_YYYY.json  — {metro_work_tract: {"_t": N, home_tract: n, ...}}
#   data/census_tracts.geojson

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(tigris)
  library(rmapshaper)
})
options(tigris_use_cache = TRUE)

dir.create("data", showWarnings = FALSE)

METRO_PREFIXES <- c("24003","24005","24013","24025","24027","24510")
YEARS          <- 2002:2023
NEIGHBOR_STATES <- c("dc","va","pa","wv","de","nj","ny")

# ── Helpers ──────────────────────────────────────────────────────────────────
fetch_md_main <- function(year) {
  fname <- sprintf("md_od_main_JT00_%d.csv.gz", year)
  dest  <- file.path("data", fname)
  url   <- sprintf("https://lehd.ces.census.gov/data/lodes/LODES8/md/od/%s", fname)
  if (!file.exists(dest)) {
    message("  Downloading ", fname, " ...")
    tryCatch(download.file(url, dest, mode="wb", quiet=TRUE),
             error=function(e){ message("    SKIP (",e$message,")"); NULL })
  }
  if (!file.exists(dest)) return(NULL)
  read_csv(dest, col_types=cols(w_geocode="c",h_geocode="c",S000="i",.default=col_skip()),
           show_col_types=FALSE)
}

# MD aux: people who live OUTSIDE MD but work IN MD
fetch_md_aux <- function(year, jt = "JT00") {
  fname <- sprintf("md_od_aux_%s_%d.csv.gz", jt, year)
  dest  <- file.path("data", fname)
  url   <- sprintf("https://lehd.ces.census.gov/data/lodes/LODES8/md/od/%s", fname)
  if (!file.exists(dest)) {
    message("  Downloading ", fname, " ...")
    tryCatch(download.file(url, dest, mode="wb", quiet=TRUE),
             error=function(e){ message("    SKIP (",e$message,")"); NULL })
  }
  if (!file.exists(dest)) return(NULL)
  read_csv(dest, col_types=cols(w_geocode="c",h_geocode="c",S000="i",.default=col_skip()),
           show_col_types=FALSE)
}

fetch_neighbor_aux <- function(year, state_abbr, jt = "JT00") {
  fname <- sprintf("%s_od_aux_%s_%d.csv.gz", state_abbr, jt, year)
  dest  <- file.path("data", fname)
  url   <- sprintf("https://lehd.ces.census.gov/data/lodes/LODES8/%s/od/%s", state_abbr, fname)
  if (!file.exists(dest)) {
    message("  Downloading ", fname, " ...")
    tryCatch(download.file(url, dest, mode="wb", quiet=TRUE),
             error=function(e){ message("    SKIP (",e$message,")"); NULL })
  }
  if (!file.exists(dest)) return(NULL)
  od <- read_csv(dest, col_types=cols(w_geocode="c",h_geocode="c",S000="i",.default=col_skip()),
                 show_col_types=FALSE)
  od %>% filter(substr(h_geocode, 1, 5) %in% METRO_PREFIXES)
}

fetch_md_federal <- function(year) {
  fname <- sprintf("md_od_main_JT04_%d.csv.gz", year)
  dest  <- file.path("data", fname)
  url   <- sprintf("https://lehd.ces.census.gov/data/lodes/LODES8/md/od/%s", fname)
  if (!file.exists(dest)) {
    message("  Downloading ", fname, " ...")
    tryCatch(download.file(url, dest, mode="wb", quiet=TRUE),
             error=function(e){ message("    SKIP (",e$message,")"); NULL })
  }
  if (!file.exists(dest)) return(NULL)
  read_csv(dest, col_types=cols(w_geocode="c",h_geocode="c",S000="i",.default=col_skip()),
           show_col_types=FALSE)
}

# ── Process each year ─────────────────────────────────────────────────────────
all_tracts <- character(0)   # all unique tract IDs seen (home + work, both directions)

for (yr in YEARS) {
  out_fwd  <- file.path("data", sprintf("od_%d.json",      yr))
  out_work <- file.path("data", sprintf("od_work_%d.json", yr))
  both_done <- file.exists(out_fwd) && file.exists(out_work)

  if (both_done) {
    message(yr, ": already done, skipping")
    ex_fwd  <- jsonlite::fromJSON(out_fwd,  simplifyVector=FALSE)
    ex_work <- jsonlite::fromJSON(out_work, simplifyVector=FALSE)
    wt_fwd  <- unlist(lapply(ex_fwd,  names)); wt_fwd  <- wt_fwd[wt_fwd  != "_t"]
    wt_work <- unlist(lapply(ex_work, names)); wt_work <- wt_work[wt_work != "_t"]
    all_tracts <- unique(c(all_tracts, wt_fwd, wt_work, names(ex_fwd), names(ex_work)))
    next
  }

  message(yr, ": processing ...")

  # ── Download all needed files ────────────────────────────────────────────
  main_od      <- fetch_md_main(yr)
  neighbor_od  <- bind_rows(lapply(NEIGHBOR_STATES, fetch_neighbor_aux, year=yr))
  fed_main     <- fetch_md_federal(yr)
  fed_neighbor <- bind_rows(lapply(NEIGHBOR_STATES, fetch_neighbor_aux, year=yr, jt="JT04"))
  md_aux       <- fetch_md_aux(yr,       "JT00")   # non-MD residents → MD workplaces
  md_aux_fed   <- fetch_md_aux(yr,       "JT04")   # non-MD federal → MD workplaces

  # ── Forward: metro HOME tracts → any work destination ────────────────────
  if (!file.exists(out_fwd)) {
    od_raw <- bind_rows(main_od, neighbor_od, fed_main, fed_neighbor)

    if (!is.null(od_raw) && nrow(od_raw) > 0) {
      od_all <- od_raw %>%
        mutate(h_tract = substr(h_geocode,1,11), w_tract = substr(w_geocode,1,11)) %>%
        filter(substr(h_tract,1,5) %in% METRO_PREFIXES) %>%
        group_by(h_tract, w_tract) %>%
        summarize(n=as.integer(sum(S000)), .groups="drop") %>%
        arrange(h_tract, desc(n))

      all_tracts <- unique(c(all_tracts, od_all$h_tract, od_all$w_tract))

      flow_list <- lapply(split(od_all, od_all$h_tract), function(df) {
        flows <- as.list(setNames(df$n, df$w_tract))
        flows[["_t"]] <- as.integer(sum(df$n))
        flows
      })
      jsonlite::write_json(flow_list, out_fwd, auto_unbox=TRUE)
      sz <- round(file.size(out_fwd)/1024)
      message("  Written: ", basename(out_fwd), " (", sz, " KB) — ",
              n_distinct(od_all$h_tract), " home tracts, ",
              n_distinct(od_all$w_tract), " work tracts, ",
              format(sum(od_all$n[od_all$n>=3]), big.mark=","), " n>=3 commuters; ",
              format(sum(od_all$n[od_all$n< 3]), big.mark=","), " n<3")
    }
  }

  # ── Reverse: metro WORK tracts ← ALL home tracts ─────────────────────────
  # Sources: MD main + MD aux (non-MD residents) + federal equivalents.
  # Filtered to w_tract in METRO_PREFIXES; home can be anywhere.
  if (!file.exists(out_work)) {
    work_raw <- bind_rows(main_od, md_aux, fed_main, md_aux_fed)

    if (!is.null(work_raw) && nrow(work_raw) > 0) {
      work_all <- work_raw %>%
        mutate(h_tract = substr(h_geocode,1,11), w_tract = substr(w_geocode,1,11)) %>%
        filter(substr(w_tract,1,5) %in% METRO_PREFIXES) %>%
        group_by(w_tract, h_tract) %>%
        summarize(n=as.integer(sum(S000)), .groups="drop") %>%
        arrange(w_tract, desc(n))

      all_tracts <- unique(c(all_tracts, work_all$h_tract, work_all$w_tract))

      work_list <- lapply(split(work_all, work_all$w_tract), function(df) {
        flows <- as.list(setNames(df$n, df$h_tract))
        flows[["_t"]] <- as.integer(sum(df$n))
        flows
      })
      jsonlite::write_json(work_list, out_work, auto_unbox=TRUE)
      sz <- round(file.size(out_work)/1024)
      message("  Written: ", basename(out_work), " (", sz, " KB) — ",
              n_distinct(work_all$w_tract), " work tracts, ",
              n_distinct(work_all$h_tract), " home tracts, ",
              format(sum(work_all$n[work_all$n>=3]), big.mark=","), " n>=3 workers; ",
              format(sum(work_all$n[work_all$n< 3]), big.mark=","), " n<3")
    }
  }
}

# ── Build census tract GeoJSON ────────────────────────────────────────────────
census_out <- "data/census_tracts.geojson"
if (!file.exists(census_out)) {
  message("\nBuilding census tract geometries ...")

  states_needed <- unique(substr(all_tracts, 1, 2))
  message("  States needed (FIPS): ", paste(sort(states_needed), collapse=", "))

  tract_list <- list()
  for (st in sort(states_needed)) {
    message("  Downloading tracts for state FIPS ", st, " ...")
    tryCatch({
      t <- tracts(state=st, year=2022, cb=TRUE, progress_bar=FALSE)
      keep <- t$GEOID[t$GEOID %in% all_tracts]
      # Always keep all metro home tracts
      metro_home <- grep(paste0("^(",paste(METRO_PREFIXES,collapse="|"),")"), t$GEOID, value=TRUE)
      keep <- union(keep, metro_home)
      t_filtered <- t %>% filter(GEOID %in% keep) %>% select(GEOID, NAME=NAMELSAD)
      message("    ", nrow(t_filtered), " / ", nrow(t), " tracts kept")
      tract_list[[st]] <- t_filtered
    }, error=function(e) message("    ERROR: ", e$message))
  }

  tracts_all  <- bind_rows(tract_list) %>% st_transform(4326)
  tracts_simp <- ms_simplify(tracts_all, keep=0.08, keep_shapes=TRUE)
  st_write(tracts_simp, census_out, delete_dsn=TRUE, quiet=TRUE)
  message("  Written: ", census_out, " (", nrow(tracts_simp), " tracts, ",
          round(file.size(census_out)/1e6,1), " MB)")
} else {
  message("\nCensus tracts already built: ", census_out)
}

# ── Summary ───────────────────────────────────────────────────────────────────
fwd_files  <- list.files("data", "^od_[0-9]{4}\\.json$")
work_files <- list.files("data", "^od_work_[0-9]{4}\\.json$")
message("\nDone. ", length(fwd_files), " forward files, ", length(work_files), " work files in data/")
