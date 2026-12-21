# TRE reviewer run

Run the analysis in the TRE with the self-contained loader `R/10_load_data.R`. The local checkout does not contain the study data, so local synthetic runs cannot verify manuscript values.

## Prepare a separate working copy

1. Copy the whole project folder into a new TRE working directory (`R/`, `tools/`, and the lookup CSVs at the project root). No separate TRE code directory is needed.
2. Preserve the previous real-data export in a separate directory. Do not overwrite it, because it is needed to compare old and new values.
3. Confirm the raw source files under `/safe/data/studie_konsumtion_och_attityder/data_raw`, their versions, and the `nr-of-bank-accounts` field. The main transaction file is `konsumtionskollen/full_data_prerecats_postt_260121.dta`, and Step 87 reads `konsumtionskollen/full_data_norecats_filters_260121.dta`.
4. Use a fresh R session in the project root. Check that the packages listed in `R/master_analysis.R`, including `data.table` and `arrow`, are available in the TRE.

Preflight writes the processed-data cache after loading, and `R/master_analysis.R` then reads that cache via `R/11_read_cache.R` instead of rereading the raw files.

Each analysis run creates `output/YYYY-MM-DD-HHMMSS/` using local time and writes its tables, figures, and `run.log` there. A suffix such as `-01` prevents collisions when runs start in the same second. The preflight creates a separate timestamped directory containing `preflight.log`. When `lowcarbon.sync_results = FALSE`, the `results/` directory is left untouched.

## Check the data source and run the pipeline

In the TRE R console from the project root, run:

```r
options(
  lowcarbon.data_mode = "tre",
  lowcarbon.sync_results = FALSE,
  warn = 1
)
source("tools/preflight_check.R", keep.source = TRUE)
```

Proceed only if the preflight says `GO` and the raw files or existing cache come from the intended input versions. The preflight does not create the analytical sample (`R/20_filter_data.R` creates it during the main run). The console prints the preflight log path even if a later check fails. `RUN: COMPLETED` means the preflight finished; it does not replace the `GO` or `NO-GO` verdict.

```r
source("R/master_analysis.R", keep.source = TRUE)
```

TRE mode uses the processed-data cache when complete. On a cache miss, `R/10_load_data.R` reads the raw TRE files and stops if a required raw file is unavailable. Local mock data are loaded only by the separate `R/12_load_mock.R`, which TRE mode never runs. The account-coverage step also stops when a requested model fails or lacks a coefficient. The benchmark bootstrap (`R/56_benchmark_bootstrap.R`) runs as part of the master script and uses 2,000 resamples.

The main loader reads `full_data_prerecats_postt_260121.dta`. `R/87_recategorized_robustness.R` reads `full_data_norecats_filters_260121.dta` or its separate cache, and applies the same aviation emission-intensity override (`AVIATION_CO2E_PER_SEK`) and annual person-category P99 caps as the main analysis.

## Keep and refresh the processed-data caches

Parquet cache files are stored in `cache/` at the project root, as a sibling of `R/` and `output/`. `R/10_load_data.R` writes `transactions.parquet`, `users.parquet`, `survey.parquet`, `monthly_incomes.parquet`, `scb_incomes.parquet`, and `sampling_frame.parquet` there after raw loading, deduplication, SCB register joins (including LISA 2018–2023 `DispInk04`), monthly bank-income aggregation, and the aviation override. `R/87_recategorized_robustness.R` caches its processed alternative transaction table as `cache/transactions_norecats.parquet` before sample filtering and P99 caps. `broad-category.csv` and `broad-category-kr.csv` are always read directly from the project root.

When all six main Parquet files exist in `cache/`, `tools/preflight_check.R` and `R/master_analysis.R` run `R/11_read_cache.R` instead of `R/10_load_data.R`. Changes to raw files or loader code are not detected automatically: delete the affected `.parquet` file(s) (or remove `cache/`) to force a rebuild on the next run. All files under `cache/` contain participant-level data and must stay inside the TRE.

## Use the diagnostic log after a failure

The log records R console output, messages and warnings that reach the runner, timestamps for each step, the R version and package versions, active filter settings, and MD5 checksums for the pipeline scripts in `R/` and static lookup CSVs. An uncaught R error includes its message and call stack with source locations when available. `RUN: FAILED` or `RUN: INTERRUPTED` identifies a stopped run.

**Do not export a log without disclosure review.** It contains the console stream and can include study results, small cells, participant identifiers, error values, and private paths. Review and redact it as required by the TRE before exporting or sharing it.

## Review the new outputs

- Use `sample_flow.csv` and `review_sample_model_audit.csv` to check the missing-density exclusion (`valid_aids_density`), the missing-income exclusion (`valid_aids_income`), credit-card exclusion, eligible sample, and each fitted model's complete-case N. The manuscript's current claims are included as comparison values, not assumed to be correct.
- Use `income_source_audit.csv` to check how many analytical participants received exact calendar-year SCB LISA income (`scb_window_match`), partial or full 2023 carry-forward (`scb_partial_carryforward`, `scb_carryforward_only`), or bank-income fallback (`kk_fallback`).
- Use `review_model_missingness.csv` to identify which model variables have missing values. It contains aggregate counts, not participant identifiers.
- Use `account_coverage_descriptives.csv` and `account_coverage_balance.csv` to review account counts by lifestyle and associations with ESI. Use `account_coverage_robustness.csv` for account-adjusted, account-stratified, and spending-to-income-restricted models.
- Read `account_coverage_model_status.csv` before interpreting those models. It records skipped, failed, and incomplete specifications. Strata with fewer than 30 complete cases and account fixed-effect models with fewer than two account groups are explicitly logged as skipped. Non-positive account counts are treated as missing.
- Use `account_coverage_income_months.csv` to review how many selected months contain recorded income. Annual income is 12 times the mean over months with income records; missing months are not counted as zero.
- Use `review_benchmark_components.csv`, `rebound_benchmark.csv`, and `waterfall_plot_values.csv` to check focal spending, non-focal spending and emissions, non-adopter intensity, the benchmark, and figure consistency. `benchmark_bootstrap.csv` records the propagated uncertainty and usable resample count.
- Use `review_spending_category_audit.csv` to compare category exclusions in spending models against benchmark intensity. Spending models and the account-coverage ratio retain credit-card transfers, while the benchmark excludes them.
- Review any non-positive focal-saving benchmark separately. `R/81_equivalence_income_tests.R` uses the absolute benchmark as its symmetric TOST margin and stops if the margin is zero or non-finite, while `R/56_benchmark_bootstrap.R` compares the observed indirect coefficient with the signed benchmark.
- Use `sensitivity_uncat_threshold.csv`, `sensitivity_uncat_window_audit.csv`, and `sensitivity_uncat_model_status.csv` to review the 5%, 10%, 15%, and 20% uncategorized thresholds. Each threshold reselects participants and complete 12-month windows, reapplies the credit-card exclusion, and rebuilds controls, flying status, and P99 caps while keeping ESI on the main-analysis scale. The 10% baseline must reproduce the main analysis or the run stops.
- The current pipeline applies the 30% credit-card-transfer exclusion but does not fit alternative credit-card thresholds.

`main/main.tex` currently distinguishes the eligible and complete-case samples, while the interaction spending table in `SI/SI.tex` lists the eligible N in its model-N column. Resolve that discrepancy from the new model exports rather than replacing it with an assumed value.

## Compare with the previous run

From the project directory in a TRE terminal, replace both paths with the actual export directories:

```bash
Rscript tools/compare_review_exports.R "/path/to/previous/output" "/path/to/current/output"
```

The script writes `review_export_comparison.csv` and `review_export_file_status.csv` to the current output directory, flagging numeric differences, percentage changes, added/removed rows, missing files, duplicate keys, and incompatible schemas.

Keep all outputs in the TRE until they pass the applicable disclosure review. Do not release participant-level files such as `sampling_ipw_weights.csv` without approval. Aggregate tables can also contain small cells and require review.
