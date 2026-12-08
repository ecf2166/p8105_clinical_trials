# Shared input tables, country identifiers, and settings for the page and explorer.
daly_df = read_rds("data/tidy/daly.rds")
trial_cause_df = read_rds("data/tidy/trial_cause.rds")
countries = read_rds("data/countries.rds")

# using a lag because we anticipate that due to the long process of getting trials approved, there is a gap between when the burden is measured and when trials are started. The lag can be adjusted to see how the results change.
lag_years = 1

# we also set a minimum number of trials for the mismatch calculations because it relies on percents and with a small number of trials the proportion that is mismatched may be misleading
min_trials = 30

trial_country = countries |>
  mutate(
    iso3 = countrycode(country, "country.name", "iso3c", warn = FALSE),
    iso3 = if_else(country == "Serbia and Montenegro", NA_character_, iso3)
  ) |>
  filter(!is.na(iso3)) |>
  distinct(nct_id, iso3)

# function for matching the burden years to the trial start years, given a lag
source("source/matched_years.R", local = TRUE)

# function for building the comparison table, which contains one row per country x analysis cause, pooling all matched years
source("source/build_comparison.R", local = TRUE)

# function for calculating the Spearman correlation to measure the alignment between trial and burden shares
source("source/safe_spearman.R", local = TRUE)

# function for summarizing the alignment between trial and burden shares, including the mismatch percentage
source("source/summarize_alignment.R", local = TRUE)
