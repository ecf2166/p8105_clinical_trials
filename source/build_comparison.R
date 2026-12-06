build_comparison = function(lag) {
  burden_years = matched_years(lag)
  trial_years = burden_years + lag
  
  burden = daly_df |>
    filter(year %in% burden_years, !is.na(iso3)) |>
    group_by(iso3, analysis_cause_id, analysis_cause) |>
    summarize(location = first(location), daly = sum(daly), .groups = "drop") |>
    group_by(iso3) |>
    mutate(daly_share = daly / sum(daly)) |>
    ungroup()
  
  trials = trial_cause_df |>
    filter(start_year %in% trial_years) |>
    transmute(nct_id, analysis_cause_id, weight = 1 / n_analysis_causes) |>
    inner_join(trial_country, by = "nct_id", relationship = "many-to-many") |>
    group_by(iso3, analysis_cause_id) |>
    summarize(trial_weight = sum(weight), n_trials = n_distinct(nct_id), .groups = "drop")
  
  burden |>
    left_join(trials, by = c("iso3", "analysis_cause_id")) |>
    mutate(across(c(trial_weight, n_trials), \(x) replace_na(x, 0))) |>
    group_by(iso3) |>
    mutate(
      n_classified_trials = round(sum(trial_weight)),
      trial_share = trial_weight / sum(trial_weight),
      trial_share_smoothed = (trial_weight + 0.5) / (sum(trial_weight) + 0.5 * n()),
      log2_ratio = log2(trial_share_smoothed / daly_share)
    ) |>
    ungroup() |>
    mutate(
      lag = lag,
      window = paste0("DALYs ", min(burden_years), "–", max(burden_years),
                      " vs trials starting ", min(trial_years), "–", max(trial_years))
    )
}