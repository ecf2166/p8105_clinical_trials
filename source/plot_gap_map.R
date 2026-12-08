# Plot one category on the shared percentage-point scale.
make_gap_map <- function(cause_name, plot_data, color_limit, start_year, end_year) {
  map_data <- plot_data |> filter(analysis_cause == cause_name)

  plot_ly(
    data         = map_data,
    type         = "choropleth",
    locations    = ~iso3,
    locationmode = "ISO-3",
    z            = ~gap_pp,
    zmin = -color_limit, zmax = color_limit, zmid = 0,
    colors = c("#a54220", "#f7f0d5", "#075e59"),
    colorbar     = list(title = "Gap (pp)"),
    height       = 450,
    text         = ~paste0(
      "<b>", location, "</b>",
      "<br>Trial-country count: ", n_trials,
      "<br>Research share: ", scales::percent(research_share, 0.1),
      "<br>Burden share: ",   scales::percent(burden_share, 0.1),
      "<br>Gap: ", round(gap_pp, 2), " pp",
      "<br>Coverage: ", scales::percent(coverage_approved, 0.1)
    ),
    hoverinfo = "text"
  ) |>
    layout(
      title = list(
        text = paste0(cause_name,
                      "<br><sup>Research share minus burden share; ",
                      start_year, "–", end_year, "</sup>"),
        font = list(size = 16)
      ),
      margin = list(t = 90, b = 20),
      geo    = list(showframe = FALSE, showcoastlines = FALSE,
                    showland  = TRUE, landcolor = "#e5e5e5",
                    projection = list(type = "natural earth"))
    )
}
