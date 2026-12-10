# Define the category lists, lifestyle mappings, labels, and default
# thresholds that the pipeline scripts share.

# Exclude income, deposit, savings, and transfer categories when computing
# total spending.
non_cost_categories <- c(
  'income_salary.kr', 'income_financial.kr', 'income_benefits.kr',
  'income_pensions.kr', 'income_refund.kr', 'income_other.kr',
  'da_credit_.kr', 'transaction.kr', 'savings.kr', 'exclude.kr'
)

# List categories that represent transfers between accounts rather than
# purchases.
transfer_like_categories <- c(
  'transaction.kr', 'savings.kr', 'exclude.kr',
  'transfer_to_creditcard.kr', 'da_credit_.kr'
)

# Exclude these non-purchase categories when computing the benchmark for
# proportional re-spending and the waterfall plot.
non_purchase_categories <- c(
  "transaction.kr", "exclude.kr", "savings.kr",
  "transfer_to_creditcard.kr", "da_credit_.kr"
)

# Map each lifestyle indicator to the column and value that identify its
# direct emissions or direct spending.
lifestyle_focal_co2e <- list(
  no_car    = list(field = "broad_category", value = "Car_Public_co2e"),
  no_flying = list(field = "broad_category", value = "Aviation_LDT_co2e"),
  no_meat   = list(field = "category",       value = "groceries.co2e")
)
lifestyle_focal_kr <- list(
  no_car    = list(field = "broad_category", value = "Car_Public_kr"),
  no_flying = list(field = "broad_category", value = "Aviation_LDT_kr"),
  no_meat   = list(field = "category",       value = "groceries.kr")
)

LIFESTYLES <- c("no_car", "no_flying", "no_meat")

# Map lifestyle identifiers to figure display labels and shared color palettes.
# Consumed by `60_waterfall.R`, `91_interaction_plot.R`,
# `92_category_decomposition_esi.R`, `93_si_figures.R`, and
# `95_lifestyle_overlap.R`.
LIFESTYLE_DISPLAY_LABELS <- c(
  no_car    = "Car-free",
  no_flying = "Flight-free",
  no_meat   = "Meat-free"
)

LIFESTYLE_COLORS <- c(
  "Car-free"    = "#4477AA",
  "Flight-free" = "#EE6677",
  "Meat-free"   = "#228833"
)

LIFESTYLE_ESI_COLORS <- c(
  "Car-free High ESI"    = "#2255AA", "Car-free Average"    = "#4477AA", "Car-free Low ESI"    = "#99BBDD",
  "Flight-free High ESI" = "#CC3344", "Flight-free Average" = "#EE6677", "Flight-free Low ESI" = "#F7AABB",
  "Meat-free High ESI"   = "#115522", "Meat-free Average"   = "#228833", "Meat-free Low ESI"   = "#88BB99"
)

LIFESTYLE_ESI_SHADES <- list(
  "Car-free"    = c("High ESI (+1 SD)" = "#2255AA", "Low ESI (\u22121 SD)" = "#99BBDD"),
  "Flight-free" = c("High ESI (+1 SD)" = "#CC3344", "Low ESI (\u22121 SD)" = "#F7AABB"),
  "Meat-free"   = c("High ESI (+1 SD)" = "#115522", "Low ESI (\u22121 SD)" = "#88BB99")
)

# List extra categories that `01_utils.R` caps at the 99th percentile.
# That helper derives the matching category names ending in `.kr` from these
# `.co2e` names.
p99_target_suffix_co2e <- c("financial_service.co2e", "transfer_to_creditcard.co2e")

# Define display labels for plots and regression tables.
plot_labels <- list(
  no_car    = "Car ownership",
  no_flying = "Air travel",
  no_meat   = "Diet",
  total     = "Total",
  direct    = "Direct",
  indirect  = "Indirect",
  high      = "High ESI",
  low       = "Low ESI"
)

interaction_model_labels <- c(
  "Total emissions Car ownership", "Direct emissions Car ownership", "Indirect emissions Car ownership",
  "Total emissions Air travel",    "Direct emissions Air travel",    "Indirect emissions Air travel",
  "Total emissions Diet",          "Direct emissions Diet",          "Indirect emissions Diet"
)
interaction_model_labels_kr <- c(
  "Total kr Car ownership", "Direct kr Car ownership", "Indirect kr Car ownership",
  "Total kr Air travel",    "Direct kr Air travel",    "Indirect kr Air travel",
  "Total kr Diet",          "Direct kr Diet",          "Indirect kr Diet"
)

# Set default thresholds and dates that `master_analysis.R` can override.
CC_SHARE_THRESHOLD_DEFAULT       <- 0.30
UNCAT_THRESHOLD_DEFAULT          <- 0.10
CONSECUTIVE_MONTHS_DEFAULT       <- 12
P99_QUANTILE_DEFAULT             <- 0.99
COVID_START_DEFAULT              <- "2020-03-01"
COVID_END_DEFAULT                <- "2021-03-01"

# Define broad categories and their labels for the waterfall and
# decomposition plots.
broad_cats_co2e <- c("Car_Public_co2e", "Aviation_LDT_co2e", "Food_co2e",
                     "Housing_co2e", "Other_products_co2e", "Other_services_co2e",
                     "Other_misc_co2e", "Vacation_LDT_co2e")
broad_cats_kr   <- sub("_co2e$", "_kr", broad_cats_co2e)

broad_labels <- c(
  "Car_Public_co2e"     = "Car & Public\nTransport",
  "Aviation_LDT_co2e"   = "Aviation &\nLong-dist Travel",
  "Food_co2e"           = "Food",
  "Housing_co2e"        = "Housing",
  "Other_products_co2e" = "Other\nProducts",
  "Other_services_co2e" = "Other\nServices",
  "Other_misc_co2e"     = "Other\nMisc",
  "Vacation_LDT_co2e"   = "Vacation\nTravel"
)
broad_labels <- c(broad_labels, setNames(unname(broad_labels), broad_cats_kr))
