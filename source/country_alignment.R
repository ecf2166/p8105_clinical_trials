# Country shares of disease burden and of trial participation, by disease category.
# Used by cross_country.Rmd and explorer/export_data.R.
# Requires tidyverse, countrycode and source/mesh_gbd_crosswalk.R to be loaded first.

# One row per location x disease category, pooled over from_year-to_year.
# A trial counts once in each country it lists, for each category it studies
# (a "trial participation"). Locations with no trials for a category keep n_trials = 0.
build_alignment = function(trial_causes, cohort, daly_df, trial_country, from_year, to_year) {
  burden = daly_df |>
    filter(between(year, from_year, to_year)) |>
    group_by(iso3, location, analysis_cause_id, analysis_cause) |>
    summarize(daly = sum(daly), .groups = "drop")

  # every approved category must have a burden row to compare against
  stopifnot(!anyNA(burden[["iso3"]]),
            all(trial_causes[["analysis_cause_id"]] %in% burden[["analysis_cause_id"]]))

  participations = trial_causes |>
    semi_join(cohort, by = "nct_id") |>
    inner_join(trial_country, by = "nct_id", relationship = "many-to-many") |>
    distinct(nct_id, iso3, analysis_cause_id) |>
    count(iso3, analysis_cause_id, name = "n_trials")

  burden |>
    left_join(participations, by = c("iso3", "analysis_cause_id")) |>
    mutate(n_trials = replace_na(n_trials, 0L)) |>
    group_by(analysis_cause_id) |>
    mutate(
      total_daly                 = sum(daly),
      total_trial_participations = sum(n_trials),
      burden_share   = daly / total_daly,
      research_share = n_trials / total_trial_participations,
      gap_pp         = 100 * (research_share - burden_share)
    ) |>
    ungroup() |>
    mutate(from_year = from_year, to_year = to_year)
}

# Reads the saved data, applies the approved MeSH-to-GBD mappings and returns
#   alignment:  one row per location x category (shares, gap, coverage)
#   coverage:   one row per location (eligible trials, share with an approved category)
#   n_cohort, n_classified: trial counts used in the page text
country_alignment = function(start_year, end_year) {
  studies   = read_rds("data/studies.rds")
  countries = read_rds("data/countries.rds")
  browse    = read_rds("data/browse_conditions.rds")
  daly_df   = read_rds("data/tidy/daly.rds")
  hierarchy = read_csv("data/crosswalk/gbd_2023_cause_hierarchy.csv", show_col_types = FALSE)

  cohort   = crosswalk_cohort(studies, start_year, end_year)
  approved = apply_mesh_crosswalk(browse, cohort, read_mesh_review(), hierarchy,
                                  allow_proposed = FALSE)

  # Convert AACT country names to 3-letter codes once per name, then keep the
  # names that match an IHME location. Serbia and Montenegro split in 2006, so it
  # cannot be assigned to one current location.
  locations = distinct(daly_df, iso3, location)
  country_codes = countries |>
    distinct(country) |>
    mutate(iso3 = countrycode(country, "country.name", "iso3c", warn = FALSE),
           iso3 = if_else(country == "Serbia and Montenegro", NA_character_, iso3)) |>
    filter(iso3 %in% locations[["iso3"]])

  trial_country = countries |>
    inner_join(country_codes, by = "country", relationship = "many-to-one") |>
    distinct(nct_id, iso3)

  # Coverage: of a location's eligible trials, the share with an approved category
  coverage = approved[["trial_audit"]] |>
    inner_join(trial_country, by = "nct_id", relationship = "many-to-many") |>
    group_by(iso3) |>
    summarize(n_eligible = n_distinct(nct_id),
              n_approved = sum(n_mapped_terms > 0), .groups = "drop") |>
    right_join(locations, by = "iso3") |>
    mutate(across(c(n_eligible, n_approved), \(x) replace_na(x, 0L)),
           coverage_approved = if_else(n_eligible > 0, n_approved / n_eligible, NA_real_))

  alignment = build_alignment(approved[["trial_causes"]], cohort, daly_df,
                              trial_country, start_year, end_year) |>
    left_join(select(coverage, -location), by = "iso3")

  list(alignment    = alignment,
       coverage     = coverage,
       n_cohort     = nrow(cohort),
       n_classified = n_distinct(approved[["trial_causes"]][["nct_id"]]))
}
