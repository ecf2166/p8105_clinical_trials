# Global Clinical Trial Landscape

Do clinical trials take place where disease burden is greatest? This P8105 Data Science I project (Fall 2026) compares interventional trials registered on ClinicalTrials.gov from 2010 to 2023 with disease burden (DALYs) from the IHME Global Burden of Disease 2023 study.

**[Visit the website](https://ecf2166.github.io/p8105_clinical_trials/)** · [Read the report](https://ecf2166.github.io/p8105_clinical_trials/report.html)

Team: Alexa Burko, Emma Fanuele, Lauren Littig, Sanyu Takirambudde

## What's in this repository

| Folder or file | What it holds |
| --- | --- |
| `index.Rmd`, `global_overview.Rmd`, `cross_country.Rmd`, `mismatch.Rmd`, `report.Rmd`, `project_proposal.Rmd`, `screencast.Rmd` | The website pages, one R Markdown file each |
| `_site.yml`, `styles.css` | Website navigation bar, theme and colors |
| `docs/` | The built website that GitHub Pages serves |
| `data/` | Saved AACT extracts (`.rds`), yearly IHME DALY files, World Bank income groups (`income_fy24.csv`), the MeSH-to-GBD review table (`crosswalk/`) and the analysis-ready tables (`tidy/`). The WHO `daly_bycountry_*.xlsx` files were used only in early exploration. |
| `source/` | R functions the pages use |
| `preparation/` | Notebooks that build the files in `data/` from the raw downloads |
| `exploratory/` | Earlier exploratory notebooks, early data cleaning and the original proposal |

## The website pages

| Page | Question | File |
| --- | --- | --- |
| Global Trial Activity | Where do trials take place, and which diseases do they study? | `global_overview.Rmd` |
| Compare Countries | For one disease, do countries with more of the burden host more of the trials? | `cross_country.Rmd` |
| Compare Diseases | Within one country, does the mix of trials match the mix of burden? | `mismatch.Rmd` |
| Report | Full methods and results | `report.Rmd` |
| Screencast | Two-minute narrated walkthrough | `screencast.Rmd` |

## How the data were prepared

1. **Trials.** `preparation/raw_data_import.Rmd` reads the November 11, 2026 AACT snapshot and saves the tables we use in `data/` (for example `studies.rds` and `countries.rds`). The raw AACT files are too large for GitHub; download them from [AACT](https://aact.ctti-clinicaltrials.org/snapshots) into a `raw_data/` folder to rerun this step.
2. **Disease categories.** Each trial's MeSH condition terms were matched to the 20 Global Burden of Disease categories we analyze. `preparation/mesh_gbd_crosswalk.Rmd` explains the method, and `data/crosswalk/mesh_gbd_review.csv` records each reviewed decision. Only approved mappings are used.
3. **Analysis tables.** `preparation/tidy_daly_trials.Rmd` combines the yearly IHME files and the reviewed mappings into the four tables in `data/tidy/`: country DALYs, income-group DALYs, trial–term records and trial–disease assignments.

## Rebuild the website

Open `Clinical Trials.Rproj` in RStudio, then use **Build > Build Website** (or run `rmarkdown::render_site()`). The pages are written to `docs/`. To rebuild a single page, run, for example, `rmarkdown::render_site("cross_country.Rmd")`.

Packages: tidyverse, plotly, DT, countrycode, knitr and rmarkdown.
