# Orchestrate the full analysis pipeline, robustness checks, manuscript and SI
# figures, reviewer audit checks, and optional syncing of exports to `results/`.
# Shared constants are defined in `R/00_constants.R` and shared helper functions
# are defined in `R/01_utils.R`. All pipeline outputs are written to `output/`.

# Enable source references so that the loader can resolve its script directory
# and paths to lookup files.
options(keep.source = TRUE)
script_dir <- tryCatch(getSrcDirectory(function() {})[1], error = function(e) NA_character_)
if (is.na(script_dir) || !nzchar(script_dir)) {
  if (file.exists("R/10_load_data.R")) script_dir <- file.path(getwd(), "R")
  else if (file.exists("10_load_data.R")) script_dir <- getwd()
  else stop("Run from the project directory or source R/master_analysis.R with keep.source = TRUE.")
}

# Anchor the working directory to the project root, which holds the category
# lookup CSVs, `output/`, and `results/`.
CODE_DIR <- normalizePath(file.path(script_dir, ".."), winslash = "/", mustWork = TRUE)
setwd(CODE_DIR)
options(konsumtion.code_dir = CODE_DIR)

required_packages <- c(
  "data.table", "dplyr", "stringr", "tidyr", "readr", "haven", "readxl",
  "clock", "collapse", "zoo", "lubridate", "ggplot2",
  "stargazer", "broom", "tidysdm", "gt", "boot", "sandwich", "lmtest",
  "gridExtra", "patchwork", "psych"
)
missing <- required_packages[!vapply(required_packages, requireNamespace,
                                     quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing) > 0) stop("Missing packages: ", paste(missing, collapse = ", "))
invisible(lapply(required_packages, function(p)
  suppressPackageStartupMessages(suppressWarnings(library(p, character.only = TRUE)))))

cat("====== Starting master analysis ======\n\n")

# Read runtime options for syncing results, rendering CSV tables as PNGs, and
# selecting the data source mode.
SYNC_RESULTS_TO_MANUSCRIPT_DIR <- getOption("lowcarbon.sync_results", TRUE)
EXPORT_CSV_TABLES_AS_PNG       <- TRUE
CSV_TABLE_ROWS_PER_PAGE        <- 35
CSV_TABLE_MAX_PAGES            <- 6
ANALYSIS_DATA_MODE             <- getOption("lowcarbon.data_mode", "auto")
if (!ANALYSIS_DATA_MODE %in% c("auto", "mock", "tre")) {
  stop("lowcarbon.data_mode must be 'auto', 'mock', or 'tre'.")
}

if (ANALYSIS_DATA_MODE == "mock") {
  Sys.setenv(USE_MOCK_DATA = "1")
  if (exists("ANALYSIS_MOCK_DATA_FILE") && nzchar(ANALYSIS_MOCK_DATA_FILE)) {
    Sys.setenv(MOCK_DATA_FILE = ANALYSIS_MOCK_DATA_FILE)
  }
} else if (ANALYSIS_DATA_MODE == "tre") {
  Sys.setenv(USE_MOCK_DATA = "0")
  Sys.unsetenv("MOCK_DATA_FILE")
} else {
  Sys.unsetenv("USE_MOCK_DATA")
}
cat("Data mode:", ANALYSIS_DATA_MODE, "\n\n")

# ---------------------------------------------------------------------------
# Phase 0: Foundation (constants, shared helpers, table PNG renderer)
# ---------------------------------------------------------------------------
source(file.path(CODE_DIR, "R", "00_constants.R"), keep.source = TRUE)
source(file.path(CODE_DIR, "R", "01_utils.R"),     keep.source = TRUE)
if (file.exists(file.path(CODE_DIR, "R", "02_csv_table_png.R"))) {
  source_R("02_csv_table_png.R")
} else {
  EXPORT_CSV_TABLES_AS_PNG <- FALSE
  message("02_csv_table_png.R not found; skipping PNG table export.")
}

# ---------------------------------------------------------------------------
# Phase 1: Data loading, sample filtering, and variable construction (10-35)
# ---------------------------------------------------------------------------
cat("--- [10] Loading data ---\n")
source_R("10_load_data.R")
if (ANALYSIS_DATA_MODE == "tre" && !isTRUE(get0("USING_REAL_DATA", ifnotfound = FALSE))) {
  stop("TRE mode requires the real loader; the local fallback cannot be used.")
}
if (!exists("output") || is.null(output) || !nzchar(output)) output <- "output"
dir.create(output, recursive = TRUE, showWarnings = FALSE)
cat(sprintf("  Users: %d | Transactions: %d | Survey: %d | Income records: %d\n",
            nrow(users), nrow(transactions), nrow(survey), nrow(monthly_incomes)))
cat("\n  Sample structure (randomsample values):\n")
print(table(users$randomsample, useNA = "always"))
cat("\n")

cat("--- [20] Filtering data ---\n")
source_R("20_filter_data.R")

cat("--- [25] Credit-card exclusion and sample flow ---\n")
source_R("25_sample_flow.R")

cat("--- [30] Building statistical variables ---\n")
source_R("30_stat_vars.R")
cat(sprintf("  Control variables: %d | ESI Cronbach's alpha: %.3f\n",
            ncol(control_data) - 1, env_alpha$total$raw_alpha))

cat("--- [32] Applying P99 category caps ---\n")
source_R("32_apply_p99_caps.R")

cat("--- [35] Descriptive tables, ESI diagnostics, and KS tests ---\n")
source_R("35_descriptives.R")

# ---------------------------------------------------------------------------
# Phase 2: Main models, benchmarks, and manuscript figures (40-70)
# ---------------------------------------------------------------------------
cat("--- [40] Running additive and interaction regressions ---\n")
source_R("40_interactions.R")

cat("--- [50] Running category regressions ---\n")
source_R("50_regressions.R")

cat("--- [55] Computing re-spending benchmark and non-adopter baselines ---\n")
source_R("55_benchmark_baselines.R")

cat("--- [58] Preparing waterfall components and plotting coordinates ---\n")
source_R("58_waterfall_data.R")

cat("--- [60] Creating waterfall plots ---\n")
source_R("60_waterfall.R")

cat("--- [70] Creating S7 category waterfall plots ---\n")
source_R("70_S7.R")

# ---------------------------------------------------------------------------
# Phase 3: Robustness checks and sensitivity analyses (80-89, B3)
# ---------------------------------------------------------------------------
cat("--- [80] Deferred consumption (extended window) tests ---\n")
source_R("80_deferred_consumption_tests.R")

cat("--- [81] Equivalence (TOST) and income x lifestyle tests ---\n")
source_R("81_equivalence_income_tests.R")

cat("--- [82] Connected bank-account coverage robustness ---\n")
source_R("82_account_coverage.R")

cat("--- [83] Uncategorized-threshold sensitivity (full reselection) ---\n")
source_R("83_uncategorized_sensitivity.R")

cat("--- [84] Lifestyle IPW and sampling-frame IPW robustness ---\n")
source_R("84_ipw_robustness.R")

cat("--- [85] Income-quartile and major-city 3-way interactions ---\n")
source_R("85_subgroup_sensitivity.R")

cat("--- [86] P99 winsorization sensitivity ladder ---\n")
source_R("86_p99_ladder.R")

cat("--- [87] Recategorized transactions robustness ---\n")
source_R("87_recategorized_robustness.R")

cat("--- [88] Green-sample replication ---\n")
source_R("88_green_sample.R")

cat("--- [89] Diet-definition robustness ---\n")
source_R("89_diet_definitions.R")

cat("--- [B3] Re-spending benchmark bootstrap ---\n")
source_R("B3_benchmark_bootstrap.R")

# ---------------------------------------------------------------------------
# Phase 4: SI diagnostics, supplementary figures, overlap, and audit (90-96)
# ---------------------------------------------------------------------------
cat("--- [90] SI residual diagnostics and HTML tables ---\n")
source_R("90_SI.R")

cat("--- [91] Continuous ESI interaction plot ---\n")
source_R("91_interaction_plot.R")

cat("--- [92] Category decomposition by ESI plot ---\n")
source_R("92_category_decomposition_esi.R")

cat("--- [93] SI coefficient and sensitivity forest plots ---\n")
source_R("93_si_figures.R")

cat("--- [95] Lifestyle overlap tables and Venn diagram ---\n")
source_R("95_lifestyle_overlap.R")

cat("--- [96] Reviewer sample, benchmark, and category audit ---\n")
source_R("96_reviewer_audit.R")

# ---------------------------------------------------------------------------
# Phase 5: Key-number console summary, table PNG export, and optional sync
# ---------------------------------------------------------------------------
cat("\n====== KEY NUMBERS FOR MANUSCRIPT ======\n\nSAMPLE:\n")
cat(sprintf("  N = %d\n  Months/person: %.1f +/- %.1f\n",
            nrow(desc_data), mean(desc_data$n_months), sd(desc_data$n_months)))
for (lf in LIFESTYLES) {
  cat(sprintf("  %s: %d (%.1f%%)\n", lf,
              sum(desc_data[[lf]]), 100 * mean(desc_data[[lf]])))
}
cat(sprintf("  Female: %d (%.1f%%)\n",
            sum(desc_data$sex == "female", na.rm = TRUE),
            100 * mean(desc_data$sex == "female", na.rm = TRUE)))
cat(sprintf("\nESI:\n  Cronbach's alpha = %.3f\n  Variance explained = %.1f%%\n",
            env_alpha$total$raw_alpha, env_fa$Vaccounted[2, 1] * 100))
cat(sprintf("\nEMISSIONS:\n  Monthly CO2e: %.0f +/- %.0f kg (median %.0f)\n",
            mean(desc_data$monthly_co2e), sd(desc_data$monthly_co2e),
            median(desc_data$monthly_co2e)))
cat(sprintf("  Monthly spending: %.0f +/- %.0f SEK\n",
            mean(desc_data$monthly_kr), sd(desc_data$monthly_kr)))
cat(sprintf("  Monthly income: %.0f +/- %.0f SEK\n\n",
            mean(desc_data$monthly_income, na.rm = TRUE),
            sd(desc_data$monthly_income, na.rm = TRUE)))

cat("MAIN RESULTS (interaction regressions, HC3 robust SEs):\n")
main_res <- read.csv(file.path(output, "interaction regressions co2e.csv"))
for (mn in c("Total emissions Car ownership", "Total emissions Air travel", "Total emissions Diet")) {
  coefs <- main_res |>
    filter(model_name == mn, grepl("TRUE$|esi:", term)) |>
    select(term, estimate, p.value)
  cat(sprintf("\n  %s:\n", mn))
  for (i in seq_len(nrow(coefs))) {
    sig <- ifelse(coefs$p.value[i] < 0.001, "***",
           ifelse(coefs$p.value[i] < 0.01,  "**",
           ifelse(coefs$p.value[i] < 0.05,  "*",
           ifelse(coefs$p.value[i] < 0.1,   ".", ""))))
    cat(sprintf("    %s: %.1f (p = %.4f) %s\n",
                coefs$term[i], coefs$estimate[i], coefs$p.value[i], sig))
  }
}

if (isTRUE(EXPORT_CSV_TABLES_AS_PNG)) {
  cat("\nRendering CSV tables to PNG images...\n")
  render_csv_tables_to_png(root_dir      = output,
                           rows_per_page = CSV_TABLE_ROWS_PER_PAGE,
                           max_pages     = CSV_TABLE_MAX_PAGES)
  cat("  Saved PNG table views next to CSV files.\n")
}

cat("\n\n====== All analyses complete ======\nOutput directory:", output, "\n\n")

if (isTRUE(SYNC_RESULTS_TO_MANUSCRIPT_DIR)) {
  target_dir <- file.path(CODE_DIR, "results")
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)

  files_to_sync <- c(
    "interaction regressions co2e.csv", "interaction regressions kr.csv",
    "interaction regressions co2e.txt", "interaction regressions kr.txt",
    "additive regressions co2e.csv", "additive regressions kr.csv",
    "additive regressions co2e.txt", "additive regressions kr.txt",
    "esi marginal effects co2e.csv", "esi marginal effects kr.csv",
    "category regression co2e.csv", "category regression kr.csv",
    "interaction_plot_predictions.csv",
    "Waterfall.png", "Waterfall_pres_main.png", "Waterfall_pres_esi.png",
    "category_decomposition_esi.png", "esi_distribution.png",
    "Residuals distribution.png", "interaction_plot.png",
    "si_forest_main.png", "si_forest_diet.png",
    "si_forest_robustness.png", "si_threshold_sensitivity.png",
    "lifestyle_overlap_venn.png",
    "sample_flow.csv", "table1_continuous.csv", "table1_categorical.csv",
    "table4_controls_descriptives.csv", "table5_esi_distribution_with_green.csv",
    "distributional_ks_tests.csv", "rebound_benchmark.csv",
    "benchmark_bootstrap.csv", "non_adopter_baselines.csv",
    "waterfall_stage_components.csv", "waterfall_rebound_values.csv",
    "waterfall_plot_values.csv", "ipw_robustness.csv",
    "robustness_sampling_ipw.csv", "robustness_sampling_ipw_summary.csv",
    "sampling_ipw_weights.csv", "sampling_ipw_cell_balance.csv",
    "sensitivity_income_quartile.csv", "sensitivity_urban_rural.csv",
    "sensitivity_uncat_threshold.csv", "sensitivity_uncat_window_audit.csv",
    "sensitivity_uncat_model_status.csv", "sensitivity_p99_ladder.csv",
    "deferred_consumption_extended_window.csv",
    "equivalence_tests.csv", "income_lifestyle_interactions.csv",
    "account_coverage_descriptives.csv", "account_coverage_balance.csv",
    "account_coverage_robustness.csv", "account_coverage_income_months.csv",
    "account_coverage_model_status.csv", "review_sample_model_audit.csv",
    "review_model_missingness.csv", "review_benchmark_components.csv",
    "review_spending_category_audit.csv",
    "robustness_green_sample.csv", "robustness_green_sample_summary.csv",
    "robustness_recategorized_summary.csv",
    "robustness_diet_definitions.csv", "robustness_diet_definitions_summary.csv",
    "lifestyle_overlap.csv", "lifestyle_overlap_summary.csv",
    "lifestyle_major_city.csv"
  )
  synced <- 0L
  missing_files <- character()
  for (nm in files_to_sync) {
    src <- file.path(output, nm)
    dst <- file.path(target_dir, nm)
    if (file.exists(src)) {
      if (isTRUE(file.copy(src, dst, overwrite = TRUE))) synced <- synced + 1L
    } else {
      missing_files <- c(missing_files, nm)
    }
  }
  cat(sprintf("Manuscript Results sync: %d/%d files copied to %s\n",
              synced, length(files_to_sync), target_dir))
  if (length(missing_files) > 0) {
    cat("  Missing (not produced in this run):\n")
    cat(paste0("    - ", missing_files, collapse = "\n"), "\n")
  }
}
