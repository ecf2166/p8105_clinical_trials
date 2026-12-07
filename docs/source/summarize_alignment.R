summarize_alignment = function(comparison, min_trials) {
  comparison |>
    filter(n_classified_trials >= min_trials) |>
    group_by(iso3, location) |>
    summarize(
      n_classified_trials = first(n_classified_trials),
      mismatch = 0.5 * sum(abs(trial_share - daly_share)),
      spearman = safe_spearman(trial_share, daly_share),
      top_burden = analysis_cause[which.max(daly_share)],
      top_research = analysis_cause[which.max(trial_share)],
      .groups = "drop"
    )
}
