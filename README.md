# Global Clinical Trial Landscape

This P8105 group project compares the geography of registered interventional trials in ClinicalTrials.gov (AACT) with disease burden from IHME GBD 2023. Open `docs/index.html` for the website. The report is in `report.Rmd`.

## Find an analysis

| Question | Source |
|---|---|
| Where do registered trials take place? | `global_overview.Rmd` |
| Does a country's research portfolio reflect its own burden? | `mismatch.Rmd` |
| Within a disease, how do countries' research and burden shares compare? | `cross_country.Rmd` |
| How do those shares compare across FY2024 income groups? | `world_bank.Rmd` |

## Trace the data

- `_raw_data_import.Rmd` documents the AACT import. `tidy_daly_trials.Rmd` prepares the DALY and trial classification tables.
- `data/crosswalk/mesh_gbd_review.csv` holds the MeSH review decisions. The cross-country primary analysis uses approved mappings. The tidy-table generator can include eligible proposed mappings according to its YAML parameter.
- `explorer/export_data.R` prepares the pooled country table used by the income analysis. Refresh it with `Rscript explorer/export_data.R` when its inputs change.
- The analysis pages build their maps, charts and searchable tables in R. Run `rmarkdown::render_site()` from the repository root to refresh the website in `docs/`.

The three small notebooks in `explorer/` keep earlier bookmarks working. Each links to the matching analysis generated from `cross_country.Rmd`, `global_overview.Rmd`, or `mismatch.Rmd`. The shared navigation markup is in `_site_header.html` and is included by `_site.yml`. Plotly and DT widgets are created with R package functions.
