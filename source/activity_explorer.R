# These country outlines come from the project's earlier explorer (commit 5ac623b).
# SVG links and the alphabetical directory both point to the same country profile.
activity_explorer <- function(counts, totals, diseases, examples, active_description) {
  escape <- htmltools::htmlEscape
  counts <- arrange(counts, country_name)
  shapes <- read_csv("source/activity_map_shapes.csv", show_col_types = FALSE) |>
    mutate(iso3 = countrycode(as.numeric(id), "iso3n", "iso3c", warn = FALSE),
           iso3 = if_else(name == "Kosovo", "XKX", iso3)) |>
    left_join(counts, by = "iso3", na_matches = "never")
  cutoffs <- c(0, 100, 1000, 10000, Inf)
  palette <- c("#c4dfcb", "#85bba6", "#418a79", "#13584f")
  cat("<div id='activity-map'><svg viewBox='0 0 920 456' width='100%' aria-label='Trial activity by country'>")
  for (i in seq_len(nrow(shapes))) {
    n <- shapes[["n_studies"]][i]
    color <- if (is.na(n)) "#d9dcda" else palette[findInterval(n, cutoffs)]
    outline <- sprintf("<path fill='%s' stroke='white' stroke-width='.4' d='%s'/>",
                       color, shapes[["path"]][i])
    if (is.na(n)) cat(outline) else {
      cat("<a href='#activity-", shapes[["iso3"]][i], "'><title>",
          escape(shapes[["country_name"]][i]), " · ", comma(n), " studies</title>",
          outline, "</a>", sep = "")
    }
  }
  cat("</svg><p>Study counts: ")
  labels <- c("1–99", "100–999", "1,000–9,999", "10,000+", "No matched count")
  for (i in seq_along(labels)) {
    cat("<span class='activity-key'><i style='background:", c(palette, "#d9dcda")[i],
        "'></i>", labels[i], "</span> ", sep = "")
  }
  cat("</p></div><details class='study-profile'><summary>Choose a country by name</summary><ul class='activity-directory'>")
  for (i in seq_len(nrow(counts))) {
    cat("<li><a href='#activity-", counts[["iso3"]][i], "'>",
        escape(counts[["country_name"]][i]), "</a></li>", sep = "")
  }
  cat("</ul></details>")

  # Index the examples once. Country and disease selections then use plain links
  # and disclosure panels, including when the HTML file is opened offline.
  records <- split(examples, paste(examples[["iso3"]], examples[["disease_category"]]))
  for (i in seq_len(nrow(counts))) {
    code <- counts[["iso3"]][i]
    rows <- filter(diseases, iso3 == code) |> arrange(desc(n_studies), disease_category)
    eligible <- filter(totals, iso3 == code) |> pull(n_eligible)
    cat("<section class='activity-profile' id='activity-", code, "'><h3>",
        escape(counts[["country_name"]][i]), "</h3><p>", 
        comma(counts[["n_studies"]][i]), " studies started during the analysis period.<br>",
        comma(sum(eligible)), " classified, active studies.</p>", sep = "")
    if (!nrow(rows)) cat("<p>No classified active studies appear for this location.</p>")
    for (j in seq_len(nrow(rows))) {
      cause <- rows[["disease_category"]][j]
      studies <- records[[paste(code, cause)]]
      cat("<details class='study-profile'><summary>", escape(cause), " · ",
          comma(rows[["n_studies"]][j]), " studies (", rows[["pct"]][j],
          "%)<span class='activity-track'><i style='width:", rows[["pct"]][j],
          "%'></i></span></summary><p>Up to 50 most recent studies, by start date.</p><ul>", sep = "")
      for (k in seq_len(nrow(studies))) {
        id <- studies[["nct_id"]][k]
        cat("<li><a href='https://clinicaltrials.gov/study/", id, "' target='_blank'>", id, "</a> · ",
            escape(studies[["brief_title"]][k]), " · ", as.character(studies[["start_date"]][k]),
            " · ", escape(studies[["overall_status"]][k]), "</li>", sep = "")
      }
      cat("</ul></details>")
    }
    cat("<a href='#activity-map'>Choose another country</a></section>\n")
  }
}
