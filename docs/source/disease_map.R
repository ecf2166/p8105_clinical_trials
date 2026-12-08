# One trace per disease. Plotly’s built-in menu displays the selected trace.
disease_map <- function(rows, limits, colors, legend_title) {
  causes <- sort(unique(dplyr::pull(rows, analysis_cause)))
  chart <- plotly::plot_ly()
  for (cause in causes) {
    subset <- dplyr::filter(rows, analysis_cause == cause)
    chart <- plotly::add_trace(
      chart, data = subset, type = "choropleth", locations = ~iso3,
      locationmode = "ISO-3", z = ~value, text = ~label, hoverinfo = "text",
      zmin = limits[1], zmax = limits[2], colors = colors,
      colorbar = list(title = legend_title), visible = cause == causes[1]
    )
  }
  buttons <- lapply(causes, function(cause) {
    list(label = cause, method = "restyle", args = list("visible", as.list(causes == cause)))
  })
  plotly::layout(chart, margin = list(t = 75),
    geo = list(showframe = FALSE, projection = list(type = "natural earth")),
    updatemenus = list(list(buttons = buttons, x = 0, xanchor = "left", y = 1.15)))
}
