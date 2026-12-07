# Global Clinical Trial Landscape

This P8105 group project compares the geography of registered interventional trials in ClinicalTrials.gov (AACT) with disease burden from IHME GBD 2023. Open `docs/index.html` for the website. The report is in `report.Rmd`.

## Find an analysis

| Question | Source |
|---|---|
| Where do registered trials take place? | `global_overview.Rmd` |
| Does a country's research portfolio reflect its own burden? | `mismatch.Rmd` |
| Within a disease, how do countries' research and burden shares compare? | `cross_country.Rmd` |
| How do those shares compare across FY2024 income groups? | `world_bank.Rmd` |

## Rebuild a page

Open the RStudio project at the repository root. With R Markdown, Pandoc, and the packages loaded by the selected page installed, run the following in the R console. This renders one page into the configured website directory, `docs/`.

```r
rmarkdown::render_site("world_bank.Rmd")
```

The income page reads the pooled country data in `explorer/assets/data.js`. The homepage reads `data/studies.rds` and `data/countries.rds`. Other analysis pages read their inputs from `data/` and `data/tidy/`.

## Trace the data

- `_raw_data_import.Rmd` documents the AACT import. `tidy_daly_trials.Rmd` prepares the DALY and trial classification tables.
- `data/crosswalk/mesh_gbd_review.csv` holds the MeSH review decisions. The cross-country primary analysis uses approved mappings. The tidy-table generator can include eligible proposed mappings according to its YAML parameter.
- `explorer/export_data.R` produces the global alignment data and joins FY2024 income groups. `explorer/export_team.R` exports the activity and within-country summaries. Run these from the repository root when their inputs change, then update the corresponding published assets in `docs/explorer/assets/`.
- `explorer/` contains the interactive pages and their source assets. Use the copy under `docs/explorer/` to test navigation to the rendered reports.
