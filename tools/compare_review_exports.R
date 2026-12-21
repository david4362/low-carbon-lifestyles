# Compare exported aggregate CSV tables from two TRE runs and write
# file-level and value-level comparison tables to the output directory of the
# current run. Run this script from the project root with:
#   Rscript tools/compare_review_exports.R <previous-output-dir> <current-output-dir>

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) {
  stop("Supply the previous and current output directories, in that order.")
}
previous_dir <- normalizePath(args[1], mustWork = TRUE)
current_dir <- normalizePath(args[2], mustWork = TRUE)
if (identical(previous_dir, current_dir)) stop("The two output directories must differ.")

files <- list(
  "sample_flow.csv" = c("Filter"),
  "table1_continuous.csv" = c("Variable"),
  "table1_categorical.csv" = c("Variable"),
  "table4_controls_descriptives.csv" = c("measure"),
  "income_source_audit.csv" = c("income_source"),
  "lifestyle_overlap.csv" = c("no_car", "no_flying", "no_meat"),
  "lifestyle_overlap_summary.csv" = c("group"),
  "lifestyle_major_city.csv" = c("group"),
  "additive regressions co2e.csv" = c("model_name", "term"),
  "additive regressions kr.csv" = c("model_name", "term"),
  "interaction regressions co2e.csv" = c("model_name", "term"),
  "interaction regressions kr.csv" = c("model_name", "term"),
  "esi marginal effects co2e.csv" = c("model_name", "esi_level"),
  "esi marginal effects kr.csv" = c("model_name", "esi_level"),
  "rebound_benchmark.csv" = c("Lifestyle"),
  "non_adopter_baselines.csv" = c("lifestyle"),
  "waterfall_stage_components.csv" = c("category", "stage"),
  "waterfall_rebound_values.csv" = c("category", "scenario"),
  "waterfall_plot_values.csv" = c("category", "scenario"),
  "benchmark_bootstrap.csv" = c("lifestyle"),
  "equivalence_tests.csv" = c("lifestyle"),
  "income_lifestyle_interactions.csv" = c("lifestyle", "outcome"),
  "distributional_ks_tests.csv" = c("Lifestyle"),
  "deferred_consumption_extended_window.csv" = c("label", "lifestyle", "outcome", "variable"),
  "ipw_robustness.csv" = c("lifestyle", "model", "variable"),
  "sensitivity_income_quartile.csv" = c("lifestyle", "variable"),
  "sensitivity_urban_rural.csv" = c("lifestyle", "variable"),
  "sensitivity_uncat_threshold.csv" = c("threshold", "lifestyle", "outcome", "variable"),
  "sensitivity_uncat_window_audit.csv" = c("threshold"),
  "sensitivity_uncat_model_status.csv" = c("threshold", "lifestyle", "outcome"),
  "sensitivity_p99_ladder.csv" = c("specification", "model_name", "term"),
  "account_coverage_descriptives.csv" = c("lifestyle", "adopter"),
  "account_coverage_balance.csv" = c("lifestyle", "variable"),
  "account_coverage_robustness.csv" = c("model_family", "lifestyle", "outcome", "specification", "variable"),
  "account_coverage_income_months.csv" = c("income_months_observed"),
  "account_coverage_model_status.csv" = c("section", "model_family", "lifestyle", "outcome", "specification"),
  "review_sample_model_audit.csv" = c("family", "unit", "model_name"),
  "review_model_missingness.csv" = c("family", "unit", "model_name", "variable"),
  "review_benchmark_components.csv" = c("lifestyle"),
  "review_spending_category_audit.csv" = c("category"),
  "robustness_sampling_ipw.csv" = c("lifestyle", "outcome", "variable"),
  "robustness_sampling_ipw_summary.csv" = c("lifestyle", "model_name", "term"),
  "robustness_green_sample.csv" = c("lifestyle", "outcome", "variable"),
  "robustness_recategorized.csv" = c("lifestyle", "outcome", "variable"),
  "robustness_diet_definitions.csv" = c("definition", "outcome", "variable"),
  "robustness_green_sample_summary.csv" = c("lifestyle", "outcome", "variable"),
  "robustness_recategorized_summary.csv" = c("lifestyle", "outcome", "variable"),
  "robustness_diet_definitions_summary.csv" = c("definition")
)

file_status <- list()
comparisons <- list()
for (filename in names(files)) {
  keys <- files[[filename]]
  old_path <- file.path(previous_dir, filename)
  new_path <- file.path(current_dir, filename)
  old_exists <- file.exists(old_path)
  new_exists <- file.exists(new_path)
  status <- data.frame(
    file = filename, status = "compared", previous_rows = NA_integer_,
    current_rows = NA_integer_, previous_only_columns = "", current_only_columns = "",
    detail = ""
  )
  if (!old_exists || !new_exists) {
    status$status <- if (!old_exists && !new_exists) "missing_both" else if (!old_exists) "missing_previous" else "missing_current"
    file_status[[length(file_status) + 1L]] <- status
    next
  }

  old <- tryCatch(read.csv(old_path, check.names = FALSE, stringsAsFactors = FALSE), error = identity)
  new <- tryCatch(read.csv(new_path, check.names = FALSE, stringsAsFactors = FALSE), error = identity)
  if (inherits(old, "error") || inherits(new, "error")) {
    status$status <- "unreadable"
    status$detail <- paste(c(if (inherits(old, "error")) conditionMessage(old),
                             if (inherits(new, "error")) conditionMessage(new)), collapse = " | ")
    file_status[[length(file_status) + 1L]] <- status
    next
  }
  status$previous_rows <- nrow(old)
  status$current_rows <- nrow(new)
  missing_keys <- union(setdiff(keys, names(old)), setdiff(keys, names(new)))
  if (length(missing_keys) > 0) {
    status$status <- "missing_keys"
    status$detail <- paste(missing_keys, collapse = ", ")
    file_status[[length(file_status) + 1L]] <- status
    next
  }
  if (anyDuplicated(old[keys]) || anyDuplicated(new[keys])) {
    status$status <- "duplicate_keys"
    status$detail <- "Comparison requires one row per key in each export."
    file_status[[length(file_status) + 1L]] <- status
    next
  }

  # Ignore unnamed row-name columns written by `write.csv(..., row.names = TRUE)`:
  # `read.csv(..., check.names = FALSE)` reads those headers as `""`, whereas
  # default `read.csv()` renames them to `"X"`.
  old_columns <- setdiff(names(old), c(keys, "X", ""))
  new_columns <- setdiff(names(new), c(keys, "X", ""))
  common_columns <- intersect(old_columns, new_columns)
  status$previous_only_columns <- paste(setdiff(old_columns, new_columns), collapse = ", ")
  status$current_only_columns <- paste(setdiff(new_columns, old_columns), collapse = ", ")
  if (nrow(old) == 0 && nrow(new) == 0) status$status <- "both_empty"
  if (length(common_columns) == 0) status$status <- "no_common_columns"
  file_status[[length(file_status) + 1L]] <- status
  if (status$status != "compared") next

  old <- old[c(keys, common_columns)]
  new <- new[c(keys, common_columns)]
  old$.previous_present <- rep(TRUE, nrow(old))
  new$.current_present <- rep(TRUE, nrow(new))
  merged <- merge(old, new, by = keys, all = TRUE, sort = FALSE,
                  suffixes = c(".previous", ".current"))
  key_text <- apply(merged[keys], 1, function(row) {
    paste(paste0(keys, "=", row), collapse = " | ")
  })
  row_status <- ifelse(is.na(merged$.previous_present), "added",
                       ifelse(is.na(merged$.current_present), "removed", "present_both"))
  for (column in common_columns) {
    old_value <- merged[[paste0(column, ".previous")]]
    new_value <- merged[[paste0(column, ".current")]]
    numeric_value <- is.numeric(old_value) && is.numeric(new_value)
    same <- (is.na(old_value) & is.na(new_value)) |
      (!is.na(old_value) & !is.na(new_value) & as.character(old_value) == as.character(new_value))
    value_status <- ifelse(row_status != "present_both", row_status,
                           ifelse(same, "unchanged", "changed"))
    difference <- rep(NA_real_, nrow(merged))
    percent_change <- rep(NA_real_, nrow(merged))
    if (numeric_value) {
      difference <- new_value - old_value
      eligible <- is.finite(old_value) & is.finite(new_value) & old_value != 0
      percent_change[eligible] <- 100 * difference[eligible] / abs(old_value[eligible])
    }
    comparisons[[length(comparisons) + 1L]] <- data.frame(
      file = filename, key = key_text, field = column,
      previous = as.character(old_value), current = as.character(new_value),
      difference = difference, percent_change = percent_change,
      status = value_status, stringsAsFactors = FALSE
    )
  }
}

status_output <- do.call(rbind, file_status)
comparison_output <- if (length(comparisons) > 0) do.call(rbind, comparisons) else
  data.frame(file = character(), key = character(), field = character(),
             previous = character(), current = character(), difference = numeric(),
             percent_change = numeric(), status = character())
write.csv(status_output, file.path(current_dir, "review_export_file_status.csv"), row.names = FALSE)
write.csv(comparison_output, file.path(current_dir, "review_export_comparison.csv"), row.names = FALSE)
cat("Saved review_export_file_status.csv and review_export_comparison.csv.\n")
