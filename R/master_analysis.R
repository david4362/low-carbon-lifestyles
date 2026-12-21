# Orchestrate the full manuscript analysis pipeline in strict numerical order,
# write all tables, figures, and `run.log` to a timestamped `output/` directory,
# and optionally sync selected exports to `results/`.

options(keep.source = TRUE)
script_dir = tryCatch(getSrcDirectory(function() {})[1], error = function(e) NA_character_)
if (is.na(script_dir) || !nzchar(script_dir)) {
  if (file.exists("R/10_load_data.R")) script_dir = file.path(getwd(), "R")
  else if (file.exists("10_load_data.R")) script_dir = getwd()
  else stop("Run from the project directory or source R/master_analysis.R with keep.source = TRUE.")
}

# Anchor the working directory to the project root, which holds the category
# lookup CSVs, `cache/`, `output/`, and `results/`.
CODE_DIR  = normalizePath(file.path(script_dir, ".."), winslash = "/", mustWork = TRUE)
CACHE_DIR = file.path(CODE_DIR, "cache")
setwd(CODE_DIR)
options(konsumtion.code_dir = CODE_DIR)

# Source pure base-R constants and run logging first so the log records every
# subsequent step, including package checks and data loading.
source(file.path(CODE_DIR, "R", "00_constants.R"),   keep.source = TRUE)
source(file.path(CODE_DIR, "R", "01_run_logging.R"), keep.source = TRUE)
RUN_OUTPUT_DIR = create_run_directory(CODE_DIR)
output = RUN_OUTPUT_DIR
.run_log_connection = file(file.path(RUN_OUTPUT_DIR, "run.log"), open = "at", encoding = "UTF-8")

# Evaluate the pipeline in the sourcing environment, as in an interactive run.
with_run_log(.run_log_connection, {
  log_run_header("master_analysis.R", CODE_DIR, RUN_OUTPUT_DIR)
  cat("Analysis log:", file.path(RUN_OUTPUT_DIR, "run.log"), "\n")

  run_step = function(script) {
    log_run_step(.run_log_connection, "START", script)
    source(file.path(CODE_DIR, "R", script), keep.source = TRUE)
    log_run_step(.run_log_connection, "END", script)
  }

  log_run_step(.run_log_connection, "START", "Package setup")
  required_packages = c(
    "data.table", "dplyr", "stringr", "tidyr", "haven", "readxl",
    "clock", "collapse", "zoo", "lubridate", "ggplot2",
    "stargazer", "tidysdm", "gt", "boot", "sandwich", "lmtest",
    "gridExtra", "patchwork", "psych", "arrow"
  )
  missing = required_packages[!vapply(required_packages, requireNamespace,
                                      quietly = TRUE, FUN.VALUE = logical(1))]
  log_package_versions(required_packages)
  if (length(missing) > 0) stop("Missing packages: ", paste(missing, collapse = ", "))
  invisible(lapply(setdiff(required_packages, "arrow"), function(p) {
    suppressPackageStartupMessages(suppressWarnings(library(p, character.only = TRUE)))
  }))
  log_run_step(.run_log_connection, "END", "Package setup")

  cat("====== Starting master analysis ======\n\n")

  # Runtime options for results syncing, PNG table rendering, and data mode.
  SYNC_RESULTS_TO_MANUSCRIPT_DIR = getOption("lowcarbon.sync_results", TRUE)
  EXPORT_CSV_TABLES_AS_PNG       = TRUE
  CSV_TABLE_ROWS_PER_PAGE        = 35
  CSV_TABLE_MAX_PAGES            = 6
  ANALYSIS_DATA_MODE             = getOption("lowcarbon.data_mode", "auto")
  if (!ANALYSIS_DATA_MODE %in% c("auto", "mock", "tre")) {
    stop("lowcarbon.data_mode must be 'auto', 'mock', or 'tre'.")
  }
  cat("Data mode:", ANALYSIS_DATA_MODE, "\n\n")

  # -------------------------------------------------------------------------
  # Phase 0: Foundation (shared helpers and CSV-to-PNG renderer)
  # -------------------------------------------------------------------------
  run_step("02_utils.R")
  run_step("03_csv_table_png.R")

  # -------------------------------------------------------------------------
  # Phase 1: Data loading, sample filtering, and variable construction (10-35)
  # -------------------------------------------------------------------------
  # The study data come from the parquet cache when it is complete and from the
  # raw TRE files otherwise. Outside the TRE, a local synthetic file replaces
  # them so that the pipeline code can be tested.
  use_tre_data = ANALYSIS_DATA_MODE == "tre" ||
    (ANALYSIS_DATA_MODE == "auto" && dir.exists(TRE_ROOT))
  if (use_tre_data && all(file.exists(file.path(CACHE_DIR, CACHE_FILES)))) {
    cat("--- [11] Reading parquet cache ---\n")
    run_step("11_read_cache.R")
  } else if (use_tre_data) {
    cat("--- [10] Loading data ---\n")
    run_step("10_load_data.R")
  } else {
    cat("--- [12] Loading synthetic mock data ---\n")
    run_step("12_load_mock.R")
  }
  output = RUN_OUTPUT_DIR
  cat("Loaded data source:", if (USING_REAL_DATA) "TRE" else "mock", "\n")
  cat(sprintf("  Users: %d | Transactions: %d | Survey: %d | SCB income records: %d | Bank income records: %d\n",
              nrow(users), nrow(transactions), nrow(survey), nrow(scb_incomes), nrow(monthly_incomes)))
  cat("\n  Sample structure (randomsample values):\n")
  print(table(users$randomsample, useNA = "always"))
  cat("\n")

  cat("--- [20] Filtering data ---\n")
  run_step("20_filter_data.R")

  cat("--- [25] Credit-card exclusion and sample flow ---\n")
  run_step("25_sample_flow.R")

  cat("--- [30] Building statistical variables ---\n")
  run_step("30_stat_vars.R")
  cat(sprintf("  Control variables: %d | ESI Cronbach's alpha: %.3f\n",
              ncol(control_data) - 1, env_alpha$total$raw_alpha))

  cat("--- [32] Applying P99 category caps ---\n")
  run_step("32_apply_p99_caps.R")

  cat("--- [35] Descriptive tables, ESI diagnostics, and KS tests ---\n")
  run_step("35_descriptives.R")

  # -------------------------------------------------------------------------
  # Phase 2: Main models, benchmarks, and manuscript figures (40-70)
  # -------------------------------------------------------------------------
  cat("--- [40] Running additive and interaction regressions ---\n")
  run_step("40_interactions.R")

  cat("--- [50] Running category regressions ---\n")
  run_step("50_regressions.R")

  cat("--- [55] Computing re-spending benchmark and non-adopter baselines ---\n")
  run_step("55_benchmark_baselines.R")

  cat("--- [56] Re-spending benchmark bootstrap ---\n")
  run_step("56_benchmark_bootstrap.R")

  cat("--- [58] Preparing waterfall components and plotting coordinates ---\n")
  run_step("58_waterfall_data.R")

  cat("--- [60] Creating waterfall plots ---\n")
  run_step("60_waterfall.R")

  cat("--- [70] Creating S7 category waterfall plots ---\n")
  run_step("70_category_waterfalls.R")

  # -------------------------------------------------------------------------
  # Phase 3: Robustness checks and sensitivity analyses (80-89)
  # -------------------------------------------------------------------------
  cat("--- [80] Deferred consumption (extended window) tests ---\n")
  run_step("80_deferred_consumption_tests.R")

  cat("--- [81] Equivalence (TOST) and income x lifestyle tests ---\n")
  run_step("81_equivalence_income_tests.R")

  cat("--- [82] Connected bank-account coverage robustness ---\n")
  run_step("82_account_coverage.R")

  cat("--- [83] Uncategorized-threshold sensitivity (full reselection) ---\n")
  run_step("83_uncategorized_sensitivity.R")

  cat("--- [84] Lifestyle IPW and sampling-frame IPW robustness ---\n")
  run_step("84_ipw_robustness.R")

  cat("--- [85] Income-quartile and major-city 3-way interactions ---\n")
  run_step("85_subgroup_sensitivity.R")

  cat("--- [86] P99 winsorization sensitivity ladder ---\n")
  run_step("86_p99_ladder.R")

  cat("--- [87] Recategorized transactions robustness ---\n")
  run_step("87_recategorized_robustness.R")

  cat("--- [88] Green-sample replication ---\n")
  run_step("88_green_sample.R")

  cat("--- [89] Diet-definition robustness ---\n")
  run_step("89_diet_definitions.R")

  # -------------------------------------------------------------------------
  # Phase 4: SI diagnostics, supplementary figures, overlap, and audit (90-96)
  # -------------------------------------------------------------------------
  cat("--- [90] SI residual diagnostics and HTML tables ---\n")
  run_step("90_si_residuals.R")

  cat("--- [91] Continuous ESI interaction plot ---\n")
  run_step("91_interaction_plot.R")

  cat("--- [92] Category decomposition by ESI plot ---\n")
  run_step("92_category_decomposition_esi.R")

  cat("--- [93] SI coefficient and sensitivity forest plots ---\n")
  run_step("93_si_figures.R")

  cat("--- [95] Lifestyle overlap tables and Venn diagram ---\n")
  run_step("95_lifestyle_overlap.R")

  cat("--- [96] Reviewer sample, benchmark, and category audit ---\n")
  run_step("96_reviewer_audit.R")

  # -------------------------------------------------------------------------
  # Phase 5: Console summary, CSV table PNG export, and optional results sync
  # -------------------------------------------------------------------------
  log_run_step(.run_log_connection, "START", "Manuscript console summary")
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
  main_res = read.csv(file.path(output, "interaction regressions co2e.csv"))
  for (mn in c("Total emissions Car ownership", "Total emissions Air travel", "Total emissions Diet")) {
    coefs = main_res |>
      filter(model_name == mn, grepl("TRUE$|esi:", term)) |>
      select(term, estimate, p.value)
    cat(sprintf("\n  %s:\n", mn))
    for (i in seq_len(nrow(coefs))) {
      cat(sprintf("    %s: %.1f (p = %.4f) %s\n",
                  coefs$term[i], coefs$estimate[i], coefs$p.value[i], sig_stars(coefs$p.value[i])))
    }
  }
  log_run_step(.run_log_connection, "END", "Manuscript console summary")

  if (EXPORT_CSV_TABLES_AS_PNG) {
    log_run_step(.run_log_connection, "START", "CSV table rendering")
    cat("\nRendering CSV tables to PNG images...\n")
    render_csv_tables_to_png(root_dir      = output,
                             rows_per_page = CSV_TABLE_ROWS_PER_PAGE,
                             max_pages     = CSV_TABLE_MAX_PAGES)
    cat("  Saved PNG table views next to CSV files.\n")
    log_run_step(.run_log_connection, "END", "CSV table rendering")
  }

  cat("\n\n====== All analyses complete ======\nOutput directory:", output, "\n\n")

  if (SYNC_RESULTS_TO_MANUSCRIPT_DIR) {
    log_run_step(.run_log_connection, "START", "Manuscript results sync")
    target_dir = file.path(CODE_DIR, "results")
    dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)

    files_to_sync = c(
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
      "table4_controls_descriptives.csv", "income_source_audit.csv",
      "table5_esi_distribution_with_green.csv",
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
    copied = file.copy(file.path(output, files_to_sync),
                       file.path(target_dir, files_to_sync),
                       overwrite = TRUE)
    cat(sprintf("Manuscript Results sync: %d/%d files copied to %s\n",
                sum(copied), length(files_to_sync), target_dir))
    log_run_step(.run_log_connection, "END", "Manuscript results sync")
  }
})
