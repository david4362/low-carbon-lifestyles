# Select analytical participants and their qualifying 12-month windows, and
# aggregate daily transactions to monthly spending and emissions.
#
# Unit of observation:
#   - `monthly_spending`, `monthly_emissions`: participant x month x category
#   - `selected_months`: participant x qualifying month
#   - `selected_aids`: eligible participant identifiers before credit-card exclusion

suppressPackageStartupMessages({
  library(dplyr)
  library(clock)
  library(collapse)
})

consecutive_months     = CONSECUTIVE_MONTHS_DEFAULT
max_cost_uncategorized = UNCAT_THRESHOLD_DEFAULT
full_month_buffer      = FULL_MONTH_BUFFER_DEFAULT
max_adults             = MAX_ADULTS_DEFAULT
covid_start            = COVID_START_DEFAULT
covid_end              = COVID_END_DEFAULT

cat("Filter configuration:\n")
cat(sprintf("  consecutive_months = %d | max_cost_uncategorized = %.2f | full_month_buffer = %d\n",
            consecutive_months, max_cost_uncategorized, full_month_buffer))
cat(sprintf("  max_adults = %d | covid_window = %s to %s | random_sample = TRUE | drop_unknown_edu = TRUE\n",
            max_adults, covid_start, covid_end))

dir.create(output, recursive = TRUE, showWarnings = FALSE)

# Keep daily transactions before app sign-up, outside the COVID-19 period, and
# within complete calendar months (excluding partial edge months via the buffer).
selected_transactions = transactions |>
  left_join(users |> select(aid, `user-created`), by = "aid") |>
  filter(date < `user-created`,
         date < covid_start | covid_end < date) |>
  group_by(aid) |>
  mutate(
    day_after_last     = add_days(max(date),  full_month_buffer),
    month_after_last   = date_build(get_year(day_after_last),  get_month(day_after_last)),
    day_before_first   = add_days(min(date), -full_month_buffer),
    month_before_first = date_build(get_year(day_before_first), get_month(day_before_first))
  ) |>
  filter(date < month_after_last, date > month_before_first) |>
  ungroup() |>
  select(-day_after_last, -month_after_last, -day_before_first, -month_before_first)

# Sum daily transactions into monthly spending and emissions by participant
# and category. `collapse::fsum` returns NA for all-NA groups, so coalesce to
# zero because an absent category in a month represents zero spending/emissions.
monthly_spending = selected_transactions |>
  select(aid, date, ends_with(".kr")) |>
  mutate(date = date_build(get_year(date), get_month(date))) |>
  pivot(ids = c("aid", "date")) |>
  rename(category = variable, kr = value) |>
  filter(category != "da_credit_.kr") |>
  fgroup_by(aid, date, category) |>
  fsummarise(kr = fsum(kr, na.rm = TRUE)) |>
  mutate(kr = coalesce(kr, 0)) |>
  left_join(broad_cat_kr, by = "category")

monthly_emissions = selected_transactions |>
  select(aid, date, ends_with(".co2e")) |>
  pivot(ids = c("aid", "date")) |>
  rename(category = variable, co2e = value) |>
  mutate(
    co2e = if_else(category %in% c("exclude.co2e", "savings.co2e", "charity.co2e"), 0, co2e),
    date = date_build(get_year(date), get_month(date))
  ) |>
  fgroup_by(aid, date, category) |>
  fsummarise(co2e = fsum(co2e, na.rm = TRUE)) |>
  mutate(co2e = coalesce(co2e, 0)) |>
  left_join(broad_cat, by = "category")

# Select the latest 12-month consecutive window per participant with
# uncategorized spending at or below the threshold.
selected_months = select_uncat_months(
  monthly_spending,
  threshold       = max_cost_uncategorized,
  window          = consecutive_months,
  min_consumption = NULL
)

# Apply the sequential sample-inclusion criteria and record each filter's
# excluded participant set for `25_sample_flow.R` and `83_uncategorized_sensitivity.R`.
all_aids = unique(users$aid)
window_income_all = compute_window_income(scb_incomes, monthly_incomes, selected_months, all_aids)
filter_sets = list(
  valid_aids_adults            = users |> filter(profile.field_profile_household_adults <= max_adults) |> pull(aid) |> unique(),
  valid_aids_consecutivemonths = monthly_spending |> semi_join(selected_months, by = c("aid", "date")) |> pull(aid) |> unique(),
  random_sample                = users |> filter(randomsample == 1) |> pull(aid) |> unique(),
  not_unknown_edu              = users |> filter(Sun2020Niva != 999) |> pull(aid) |> unique(),
  # Population density is a model control, so participants without a matched
  # DeSO density cannot enter any regression.
  valid_aids_density           = users |> filter(!is.na(pop_density)) |> pull(aid) |> unique(),
  valid_aids_income            = window_income_all |> filter(!is.na(monthly_income)) |> pull(aid),
  all_aids                     = all_aids
)

filtered      = lapply(filter_sets, function(keep) sort(setdiff(all_aids, keep)))
selected_aids = Reduce(intersect, filter_sets)

rm(selected_transactions, all_aids, window_income_all, filter_sets)
invisible(gc())
