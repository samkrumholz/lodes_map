# Exports a compact {5-digit county FIPS: "County Name, ST"} lookup for
# tract tooltips on the nationwide map (built-in tigris::fips_codes data,
# no download needed).
suppressPackageStartupMessages(library(tigris))
setwd("C:/Users/krumh/Claude/lodes_map")
data(fips_codes)
fips_codes$fips <- paste0(fips_codes$state_code, fips_codes$county_code)
fips_codes$label <- paste0(gsub(" County$| Parish$| Borough$", "", fips_codes$county), ", ", fips_codes$state)
lookup <- setNames(as.list(fips_codes$label), fips_codes$fips)
jsonlite::write_json(lookup, "data/national/county_names.json", auto_unbox = TRUE)
cat("Wrote", length(lookup), "county names,",
    round(file.size("data/national/county_names.json")/1024), "KB\n")
