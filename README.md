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
- `explorer/export_data.R` produces the global alignment data and joins FY2024 income groups. `explorer/export_team.R` exports the activity and within-country summaries. Run these from the repository root when their inputs change, then update the corresponding published assets in `docs/explorer/assets/`.
- `explorer/` contains the interactive pages and their source assets. Use the copy under `docs/explorer/` to test navigation to the rendered reports.
