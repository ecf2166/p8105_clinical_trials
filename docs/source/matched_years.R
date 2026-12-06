matched_years = function(lag) {
  burden_years = sort(unique(daly_df$year))
  burden_years[(burden_years + lag) %in% unique(trial_cause_df$start_year)]
}