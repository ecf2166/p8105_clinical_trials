# Refresh the two team sections from the project root:
# Rscript explorer/export_team.R
library(tidyverse)
library(countrycode)

# Emma's notebook defines the lag, minimum count, fractional trial weights,
# and mismatch statistic. Execute the original definitions, skipping its plots.
report = readLines("mismatch.Rmd")
for (label in c("setup", "load-data", "functions")) {
  first = grep(paste0("^```\\{r ", label, "[,}]"), report)
  stopifnot(length(first) == 1)
  last = which(seq_along(report) > first & report == "```")[1]
  eval(parse(text = report[(first + 1):(last - 1)]))
}
comparison = build_comparison(lag_years)
country_mix = summarize_alignment(comparison, min_trials)
mix_rows = comparison |>
  semi_join(country_mix, by = "iso3") |>
  select(iso3, analysis_cause, daly_share, trial_share, log2_ratio, n_trials)
lag_summary = map_dfr(0:3, function(lag) {
  result = build_comparison(lag)
  eligible = summarize_alignment(result, min_trials)
  tibble(lag, window = first(result$window), countries = nrow(eligible),
         mismatch = median(eligible$mismatch), rho = median(eligible$spearman, na.rm = TRUE))
})

# Lauren uses the shared analysis window, deduplicating the same trial within
# each country.
years_keep = 2010L:2023L
studies = read_rds("data/studies.rds") |>
  transmute(nct_id, year = lubridate::year(start_date)) |>
  distinct(nct_id, .keep_all = TRUE)
starts = studies |> filter(year %in% years_keep) |> count(year)
recent = studies |> filter(year %in% years_keep)
sites = trial_country |> semi_join(recent, by = "nct_id")
mesh_ids = read_rds("data/tidy/trial_terms.rds") |> distinct(nct_id)
mesh_sites = sites |> semi_join(mesh_ids, by = "nct_id")
activity = sites |> count(iso3, name = "studies") |>
  left_join(count(mesh_sites, iso3, name = "with_mesh"), by = "iso3") |>
  mutate(with_mesh = replace_na(with_mesh, 0L),
         location = countrycode(iso3, "iso3c", "country.name")) |>
  arrange(desc(studies), location)
activity_causes = mesh_sites |>
  inner_join(trial_cause_df |> select(nct_id, analysis_cause), by = "nct_id",
             relationship = "many-to-many") |>
  distinct(nct_id, iso3, analysis_cause) |> count(iso3, analysis_cause, name = "studies")

checks = mix_rows |> summarize(burden = sum(daly_share), trials = sum(trial_share), .by = iso3)
stopifnot(all(abs(checks$burden - 1) < 1e-8), all(abs(checks$trials - 1) < 1e-8),
          !anyNA(activity$location), !anyDuplicated(activity$iso3),
          all(activity$studies >= activity$with_mesh))
payload = list(starts = starts, activity = activity, activity_causes = activity_causes,
               categories = sort(unique(trial_cause_df$analysis_cause)),
               mix = country_mix, mix_rows = mix_rows, sensitivity = lag_summary,
               window = first(comparison$window), minimum = min_trials,
               proposals = unique(trial_cause_df$proposed_mappings_allowed),
               activity_years = years_keep)
stopifnot(length(payload$proposals) == 1L)
writeLines(paste0("window.teamResults = ", jsonlite::toJSON(payload, digits = 8,
           auto_unbox = TRUE, na = "null"), ";"), "explorer/assets/team-data.js")
