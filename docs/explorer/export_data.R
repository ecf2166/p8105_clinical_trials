# Run from the repository root to refresh the pooled R data and map.
library(tidyverse)
library(countrycode)
source("source/mesh_gbd_crosswalk.R")
source("source/country_alignment.R")

start_year = 2010L
end_year = 2023L
results = country_alignment(start_year, end_year)
country_coverage = results[["coverage"]]
alignment = results[["alignment"]]

income = readr::read_csv("explorer/income_fy24.csv", show_col_types = FALSE)
places = country_coverage |>
  left_join(income, by = "iso3") |>
  transmute(iso3, name = location, income_group, eligible = n_eligible,
            approved = n_approved,
            map_id = countrycode::countrycode(iso3, "iso3c", "iso3n", warn = FALSE))
rows = alignment |> select(iso3, cause = analysis_cause, daly, trials = n_trials)

# The income analysis uses the same rows and membership as the map.
pooled = rows |>
  left_join(places |> select(iso3, income_group), by = "iso3", relationship = "many-to-one") |>
  mutate(from_year = start_year, to_year = end_year)
saveRDS(pooled, "data/tidy/country_cause_pooled.rds")

payload = list(start = start_year, end = end_year, locations = places, records = rows)
writeLines(paste0("window.atlasData = ", jsonlite::toJSON(payload, digits = NA,
           auto_unbox = TRUE, na = "null"), ";"), "explorer/assets/data.js")
