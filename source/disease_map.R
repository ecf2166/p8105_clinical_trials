# Embed Plotly's world boundaries so local previews also work offline.
# Source: https://cdn.plot.ly/world_110m.json
with_world_boundaries <- function(chart) {
  boundary_url <- base64enc::dataURI(file = "source/world_110m.json",
                                      mime = "application/json")
  # Plotly appends a filename. A URL fragment keeps it outside the embedded data.
  plotly::config(chart, topojsonURL = paste0(boundary_url, "#"))
}

# Keep one map and one legend. Selecting a disease replaces its country data.
disease_map <- function(rows, limits, colors, legend_title, title = NULL) {
  groups <- split(rows, rows[["analysis_cause"]])
  chart <- plotly::plot_ly(
    data = groups[[1]], type = "choropleth", locations = ~iso3,
    locationmode = "ISO-3", z = ~value, text = ~label, hoverinfo = "text",
    zmin = limits[1], zmax = limits[2], colors = colors,
    marker = list(line = list(color = "white", width = 0.5)),
    colorbar = list(title = legend_title)
  )

  buttons <- lapply(names(groups), function(cause) {
    selected <- groups[[cause]]
    trace_updates <- list(locations = list(selected[["iso3"]]),
                          z = list(selected[["value"]]), text = list(selected[["label"]]))
    if (!is.null(title)) {
      list(label = cause, method = "update",
           args = list(trace_updates, list("title.text" = paste0(cause, title))))
    } else {
      list(label = cause, method = "restyle", args = list(trace_updates))
    }
  })

  first_cause <- names(groups)[1]
  plotly::layout(chart,
    title = if (!is.null(title)) list(text = paste0(first_cause, title), font = list(size = 15)) else NULL,
    margin = list(t = if (!is.null(title)) 80 else 75),
    geo = list(
      showframe = FALSE, showcoastlines = FALSE,
      showland = TRUE, landcolor = "#e5e5e5",
      showcountries = TRUE, countrycolor = "white",
      projection = list(type = "natural earth"),
      lataxis = list(range = c(-58, 85))
    ),
    updatemenus = list(list(buttons = buttons, x = 0, xanchor = "left", y = 1.15))) |>
    with_world_boundaries()
}
