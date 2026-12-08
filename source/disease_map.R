# Embed Plotly's world boundaries so local previews also work offline.
# Source: https://cdn.plot.ly/world_110m.json
with_world_boundaries <- function(chart) {
  boundary_url <- base64enc::dataURI(file = "source/world_110m.json",
                                      mime = "application/json")
  # Plotly appends a filename. A URL fragment keeps it outside the embedded data.
  plotly::config(chart, topojsonURL = paste0(boundary_url, "#"))
}

# Keep one map and one legend. Selecting a disease replaces its country data.
disease_map <- function(rows, limits, colors, legend_title) {
  groups <- split(rows, rows[["analysis_cause"]])
  chart <- plotly::plot_ly(
    data = groups[[1]], type = "choropleth", locations = ~iso3,
    locationmode = "ISO-3", z = ~value, text = ~label, hoverinfo = "text",
    zmin = limits[1], zmax = limits[2], colors = colors,
    colorbar = list(title = legend_title)
  )

  buttons <- lapply(names(groups), function(cause) {
    selected <- groups[[cause]]
    # Plotly expects one vector of locations, values, and labels per trace.
    updates <- list(locations = list(selected[["iso3"]]),
                    z = list(selected[["value"]]), text = list(selected[["label"]]))
    list(label = cause, method = "restyle", args = list(updates))
  })

  plotly::layout(chart, margin = list(t = 75),
    geo = list(showframe = FALSE, projection = list(type = "natural earth")),
    updatemenus = list(list(buttons = buttons, x = 0, xanchor = "left", y = 1.15))) |>
    with_world_boundaries()
}
