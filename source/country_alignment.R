# Pool burden and approved trial-country participations within the same years.
build_alignment <- function(trial_causes, full_cohort, daly_df, trial_country, from_year, to_year) {
  years    <- seq.int(from_year, to_year)
  selected <- crosswalk_cohort(full_cohort, from_year, to_year)

  burden_rows <- daly_df |> filter(year %in% years)

  stopifnot(!anyNA(burden_rows$iso3), all(is.finite(burden_rows$daly)),
            all(burden_rows$daly >= 0),
            !anyDuplicated(burden_rows[c("iso3", "year", "analysis_cause_id")]),
            nrow(burden_rows) == n_distinct(daly_df$iso3) *
              n_distinct(daly_df$analysis_cause_id) * length(years),
            all(trial_causes$analysis_cause_id %in% burden_rows$analysis_cause_id))

  burden <- burden_rows |>
    group_by(iso3, location, analysis_cause_id, analysis_cause) |>
    summarize(daly = sum(daly), .groups = "drop")

  participations <- trial_causes |>
    semi_join(selected, by = "nct_id") |>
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
      burden_share   = if_else(total_daly > 0, daly / total_daly, NA_real_),
      research_share = if_else(total_trial_participations > 0,
                               n_trials / total_trial_participations, NA_real_),
      gap_pp = 100 * (research_share - burden_share)
    ) |>
    ungroup() |>
    mutate(from_year = from_year, to_year = to_year)
}

# Used by both the analysis page and the explorer export.
country_alignment <- function(start_year, end_year) {
  studies   <- read_rds("data/studies.rds")
  countries <- read_rds("data/countries.rds")
  browse    <- read_rds("data/browse_conditions.rds")
  daly_df   <- read_rds("data/tidy/daly.rds")
  hierarchy <- read_csv("data/crosswalk/gbd_2023_cause_hierarchy.csv",
                        show_col_types = FALSE)
  review    <- read_csv("data/crosswalk/mesh_gbd_review.csv",
                        col_types = cols(
                          review_decision    = col_character(),
                          reviewed_gbd_cause_id = col_integer(),
                          reviewer           = col_character(),
                          review_note        = col_character()
                        ),
                        show_col_types = FALSE)

  full_cohort <- crosswalk_cohort(studies, start_year, end_year)
  approved    <- apply_mesh_crosswalk(browse, full_cohort, review, hierarchy,
                                      allow_proposed = FALSE)

  locations  <- daly_df |> distinct(iso3, location)

  country_lookup <- countries |>
    distinct(country) |>
    mutate(
      iso3    = countrycode(country, "country.name", "iso3c", warn = FALSE),
      iso3    = if_else(country == "Serbia and Montenegro", NA_character_, iso3),
      matched = !is.na(iso3) & iso3 %in% locations$iso3
    )

  trial_country <- countries |>
    left_join(country_lookup, by = "country", relationship = "many-to-one") |>
    filter(matched) |>
    distinct(nct_id, iso3)

  trial_audit <- approved$trial_audit |>
    mutate(
      mapped_approved    = n_mapped_terms > 0
    )

  country_coverage <- trial_audit |>
    inner_join(trial_country, by = "nct_id", relationship = "many-to-many") |>
    group_by(iso3) |>
    summarize(
      n_eligible = n_distinct(nct_id),
      n_approved = sum(mapped_approved),
      .groups = "drop"
    ) |>
    right_join(locations, by = "iso3") |>
    mutate(
      across(starts_with("n_"), ~replace_na(.x, 0L)),
      coverage_approved = if_else(n_eligible > 0, n_approved / n_eligible, NA_real_)
    )

  alignment <- build_alignment(approved$trial_causes, full_cohort, daly_df, trial_country, start_year, end_year) |>
    left_join(country_coverage |> select(-location), by = "iso3")

  list(alignment = alignment, coverage = country_coverage)
}
