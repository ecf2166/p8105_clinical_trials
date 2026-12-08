matched_years = function(lag) {
  burden_years = sort(unique(pull(daly_df, year)))
  burden_years[(burden_years + lag) %in% unique(pull(trial_cause_df, start_year))]
}