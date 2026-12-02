report = readLines("sanyu_alignment.Rmd")
params = list(start_year = 2010L, end_year = 2023L, min_country_trials = 30L)
for (label in c("setup", "classify", "countries", "coverage", "country-coverage", "alignment-function")) {
  start = grep(paste0("^```\\{r ", label, "[,}]"), report)
  finish = which(seq_along(report) > start & report == "```")[1]
  eval(parse(text = report[(start + 1):(finish - 1)]))
}

income = readr::read_csv("explorer/income_fy24.csv", show_col_types = FALSE)
places = country_coverage |>
  left_join(income, by = "iso3") |>
  transmute(iso3, name = location, income_group, eligible = n_eligible,
            approved = n_approved,
            map_id = countrycode::countrycode(iso3, "iso3c", "iso3n", warn = FALSE))
rows = alignment |> select(iso3, cause = analysis_cause, daly, trials = n_trials)

payload = list(start = start_year, end = end_year, locations = places, records = rows)
writeLines(paste0("window.atlasData = ", jsonlite::toJSON(payload, digits = NA,
           auto_unbox = TRUE, na = "null"), ";"), "explorer/assets/data.js")