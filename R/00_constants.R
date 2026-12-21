# Define the constants, file paths, category lists, lifestyle mappings,
# display labels, color palettes, and default thresholds shared across the
# pipeline.

# TRE study root and processed parquet cache filenames in `cache/` (sibling of
# `R/` in the project root). Consumed by `master_analysis.R`, `10_load_data.R`,
# `11_read_cache.R`, and `tools/preflight_check.R`.
TRE_ROOT = file.path("/safe", "data", "studie_konsumtion_och_attityder")
CACHE_FILES = c(
  "transactions.parquet", "users.parquet", "survey.parquet",
  "monthly_incomes.parquet", "scb_incomes.parquet", "sampling_frame.parquet"
)

# Calendar years of SCB LISA files carrying disposable income (`DispInk04`,
# 100-SEK units). `JE_Lev_LISA_2024.txt` carries education only because
# register income lags by one year. Consumed by `10_load_data.R` and
# `compute_window_income()` in `02_utils.R`.
LISA_INCOME_YEARS = 2018:2023

# Canonical aviation emission intensity (kg CO2e per SEK): 0.08 kg CO2/pkm
# combustion with a 1.5 non-CO2 uplift and 20% upstream emissions, divided by
# an average ticket price of 0.82 SEK/pkm (~0.166 kg CO2e/SEK). Consumed by
# `10_load_data.R`, `12_load_mock.R`, and `87_recategorized_robustness.R`.
AVIATION_CO2E_PER_SEK = (0.08 * 1.5 + 0.08 * 0.20) / 0.82

# Exclude income, deposit, savings, and transfer categories when computing
# total spending.
non_cost_categories = c(
  "income_salary.kr", "income_financial.kr", "income_benefits.kr",
  "income_pensions.kr", "income_refund.kr", "income_other.kr",
  "da_credit_.kr", "transaction.kr", "savings.kr", "exclude.kr"
)

# Categories representing inter-account transfers rather than purchases.
# Excluded when computing non-focal spending for the proportional re-spending
# benchmark and waterfall figures.
transfer_like_categories = c(
  "transaction.kr", "savings.kr", "exclude.kr",
  "transfer_to_creditcard.kr", "da_credit_.kr"
)
non_purchase_categories = transfer_like_categories

# Map each lifestyle indicator to the column and value that identify its
# direct emissions or direct spending.
lifestyle_focal_co2e = list(
  no_car    = list(field = "broad_category", value = "Car_Public_co2e"),
  no_flying = list(field = "broad_category", value = "Aviation_LDT_co2e"),
  no_meat   = list(field = "category",       value = "groceries.co2e")
)
lifestyle_focal_kr = list(
  no_car    = list(field = "broad_category", value = "Car_Public_kr"),
  no_flying = list(field = "broad_category", value = "Aviation_LDT_kr"),
  no_meat   = list(field = "category",       value = "groceries.kr")
)

LIFESTYLES = c("no_car", "no_flying", "no_meat")

# Map lifestyle identifiers to figure display labels and shared color palettes.
# Consumed by `58_waterfall_data.R`, `60_waterfall.R`, `90_si_residuals.R`,
# `91_interaction_plot.R`, `92_category_decomposition_esi.R`,
# `93_si_figures.R`, `95_lifestyle_overlap.R`, and `96_reviewer_audit.R`.
LIFESTYLE_DISPLAY_LABELS = c(
  no_car    = "Car-free",
  no_flying = "Flight-free",
  no_meat   = "Meat-free"
)

LIFESTYLE_COLORS = c(
  "Car-free"    = "#4477AA",
  "Flight-free" = "#EE6677",
  "Meat-free"   = "#228833"
)

LIFESTYLE_ESI_COLORS = c(
  "Car-free High ESI"    = "#2255AA", "Car-free Average"    = "#4477AA", "Car-free Low ESI"    = "#99BBDD",
  "Flight-free High ESI" = "#CC3344", "Flight-free Average" = "#EE6677", "Flight-free Low ESI" = "#F7AABB",
  "Meat-free High ESI"   = "#115522", "Meat-free Average"   = "#228833", "Meat-free Low ESI"   = "#88BB99"
)

LIFESTYLE_ESI_SHADES = list(
  "Car-free"    = c("High ESI (+1 SD)" = "#2255AA", "Low ESI (\u22121 SD)" = "#99BBDD"),
  "Flight-free" = c("High ESI (+1 SD)" = "#CC3344", "Low ESI (\u22121 SD)" = "#F7AABB"),
  "Meat-free"   = c("High ESI (+1 SD)" = "#115522", "Low ESI (\u22121 SD)" = "#88BB99")
)

# Extra categories that `02_utils.R` caps at the 99th percentile alongside
# every `*_other` category. Matching `.kr` names are derived from these `.co2e`
# names.
p99_target_suffix_co2e = c("financial_service.co2e", "transfer_to_creditcard.co2e")

# Display labels for plots and regression tables.
plot_labels = list(
  no_car    = "Car ownership",
  no_flying = "Air travel",
  no_meat   = "Diet",
  total     = "Total",
  direct    = "Direct",
  indirect  = "Indirect",
  high      = "High ESI",
  low       = "Low ESI"
)

interaction_model_labels = c(
  "Total emissions Car ownership", "Direct emissions Car ownership", "Indirect emissions Car ownership",
  "Total emissions Air travel",    "Direct emissions Air travel",    "Indirect emissions Air travel",
  "Total emissions Diet",          "Direct emissions Diet",          "Indirect emissions Diet"
)
interaction_model_labels_kr = c(
  "Total kr Car ownership", "Direct kr Car ownership", "Indirect kr Car ownership",
  "Total kr Air travel",    "Direct kr Air travel",    "Indirect kr Air travel",
  "Total kr Diet",          "Direct kr Diet",          "Indirect kr Diet"
)

# Analytical sample thresholds and dates.
CC_SHARE_THRESHOLD_DEFAULT = 0.30
UNCAT_THRESHOLD_DEFAULT    = 0.10
CONSECUTIVE_MONTHS_DEFAULT = 12
P99_QUANTILE_DEFAULT       = 0.99
FULL_MONTH_BUFFER_DEFAULT  = 3
MAX_ADULTS_DEFAULT         = 1
COVID_START_DEFAULT        = "2020-03-01"
COVID_END_DEFAULT          = "2021-03-01"

# Broad categories and display labels for waterfall and decomposition plots.
broad_cats_co2e = c(
  "Car_Public_co2e", "Aviation_LDT_co2e", "Food_co2e",
  "Housing_co2e", "Other_products_co2e", "Other_services_co2e",
  "Other_misc_co2e", "Vacation_LDT_co2e"
)
broad_cats_kr = sub("_co2e$", "_kr", broad_cats_co2e)

broad_labels = c(
  "Car_Public_co2e"     = "Car & Public\nTransport",
  "Aviation_LDT_co2e"   = "Aviation &\nLong-dist Travel",
  "Food_co2e"           = "Food",
  "Housing_co2e"        = "Housing",
  "Other_products_co2e" = "Other\nProducts",
  "Other_services_co2e" = "Other\nServices",
  "Other_misc_co2e"     = "Other\nMisc",
  "Vacation_LDT_co2e"   = "Vacation\nTravel"
)
broad_labels = c(broad_labels, setNames(unname(broad_labels), broad_cats_kr))
