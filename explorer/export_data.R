# Run from the repository root to refresh the pooled income-analysis data.
library(tidyverse)
library(countrycode)
source("source/mesh_gbd_crosswalk.R")
source("source/country_alignment.R")

start_year = 2010L
end_year = 2023L
results = country_alignment(start_year, end_year)
alignment = results[["alignment"]]
income = readr::read_csv("explorer/income_fy24.csv", show_col_types = FALSE)
pooled = alignment |>
  select(iso3, cause = analysis_cause, daly, trials = n_trials) |>
  left_join(income |> select(iso3, income_group), by = "iso3", relationship = "many-to-one") |>
  mutate(from_year = start_year, to_year = end_year)
saveRDS(pooled, "data/tidy/country_cause_pooled.rds")
