# Rows contain one country's categories in descending order of DALY share.
country_profile <- function(rows) {
  pct <- function(x) scales::percent(x, accuracy = 0.1)
  fmt <- function(x) scales::comma(x)
  escape <- htmltools::htmlEscape
  cat("<div class='result-story'><li>Largest share of burden: <strong>",
      escape(rows[["top_burden"]][1]), "</strong></li><li>Largest share of trial activity: <strong>",
      escape(rows[["top_research"]][1]), "</strong></li><li>Overall mismatch: ",
      pct(rows[["mismatch"]][1]), " across ", fmt(rows[["n_classified_trials"]][1]),
      " classified trials.</li></div>", sep = "")
  cat("<div class='country-priorities-grid'><div><h4>Five largest causes of local burden</h4>")
  for (i in seq_len(min(5, nrow(rows)))) {
    cat("<div class='mix-line'><strong>", escape(rows[["analysis_cause"]][i]), "</strong>", sep = "")
    for (measure in c("daly_share", "trial_share")) {
      value <- rows[[measure]][i]
      label <- if (measure == "daly_share") "Burden" else "Trials"
      cat("<div class='mix-pair'>", label, "<span class='mix-track'><i class='", measure,
          "' style='width:", 100 * value, "%'></i></span><span>", pct(value),
          "</span></div>", sep = "")
    }
    cat("</div>")
  }
  table <- dplyr::transmute(rows, Category = analysis_cause, Burden = pct(daly_share),
                            Trials = pct(trial_share), `Gap (pp)` = round(100 * (trial_share - daly_share), 1))
  cat("</div><div class='scroll'><h4>All disease categories</h4>",
      as.character(knitr::kable(table, format = "html")), "</div></div>\n\n")
}

