# TRE reviewer run

Run the revised analysis in the TRE with the project-local shared data loader. The local checkout does not contain the study data, so its outputs cannot verify manuscript values.

## Prepare a separate working copy

1. Copy the whole project folder into a new TRE working directory. Include `R/load_common_data.R`, `R/10_load_data.R`, the lookup CSVs, and all other scripts. No separate TRE code directory is needed.
2. Preserve the previous real-data export in a separate directory. Do not overwrite it, because it is needed to compare old and new values.
3. Confirm the raw source files, their versions, and the `nr-of-bank-accounts` field. The shared core reads from `/safe/data/studie_konsumtion_och_attityder/data_raw`; the main transaction file is `konsumtionskollen/full_data_norecats_filters_260121.dta`.
4. Use a fresh R session in the project root. Check that the packages listed in `R/master_analysis.R`, including `data.table`, are available in the TRE.

The shared core builds a large long transaction table before the adapter releases it. Allow sufficient memory. Preflight and the master script each load the raw files.

The pipeline writes all tables and figures to `output/`. When `lowcarbon.sync_results = FALSE`, the `results/` directory is left untouched. Still use a separate working copy in the TRE so previous exports in `output/` are never overwritten.

## Check the data source and run the pipeline

In the TRE R console, run:

```r
options(
  lowcarbon.data_mode = "tre",
  lowcarbon.sync_results = FALSE,
  warn = 1
)
source("R/05_preflight_check.R", keep.source = TRUE)
```

Proceed only if the preflight says `GO`, the loader messages identify the project-local shared core, and the input files are the intended versions. The real-loader flag confirms which loader was invoked; it does not verify the data versions or prove equivalence with the earlier TRE-only loader. The preflight does not create the analytical sample. The filter step creates it during the main run.

```r
source("R/master_analysis.R", keep.source = TRUE)
```

TRE mode stops if a required raw file or the project-local loader is unavailable; it never falls back to local data. The account-coverage step also stops when a requested model fails or lacks a coefficient. Save the console output and warnings. The benchmark bootstrap runs as part of the master script and uses 2,000 resamples.

The main loader reads `full_data_norecats_filters_260121.dta`. `R/87_recategorized_robustness.R` normally reads that same file again, caps its daily cells, and does not apply the main aviation override. When the paths match, the script warns that this is not a comparison of distinct transaction classifications. Do not interpret that output as recategorized-versus-original robustness.

The console reports the actual output directory. With the default label it is `output/no filtering/`. Do not treat files from an earlier run in the same directory as newly generated results.

## Review the new outputs

- Use `sample_flow.csv` and `review_sample_model_audit.csv` to check the credit-card exclusion, eligible sample, and each fitted model's complete-case N. The manuscript's current claims are included as comparison values, not assumed to be correct.
- Use `review_model_missingness.csv` to identify which model variables have missing values. It contains aggregate counts, not participant identifiers.
- Use `account_coverage_descriptives.csv` and `account_coverage_balance.csv` to review account counts by lifestyle and associations with ESI. Use `account_coverage_robustness.csv` for account-adjusted, account-stratified, and spending-to-income-restricted models.
- Read `account_coverage_model_status.csv` before interpreting those models. It records skipped, failed, and incomplete specifications. The existing rule skips strata with fewer than 30 complete cases and account fixed-effect models with fewer than two account groups. Counts below one are treated as missing, and conflicting account counts for a participant stop the script rather than selecting a snapshot.
- Use `account_coverage_income_months.csv` to review how many selected months contain recorded income. Annual income is 12 times the mean over months with income records; missing months are not counted as zero. The spending-to-income bands are coverage proxies, not independent proof that all accounts or purchases are observed.
- Use `review_benchmark_components.csv`, `rebound_benchmark.csv`, and `waterfall_plot_values.csv` to check focal spending, non-focal spending and emissions, non-adopter intensity, the benchmark, and figure consistency. `benchmark_bootstrap.csv` records the propagated uncertainty and the number of usable resamples.
- Use `review_spending_category_audit.csv` to compare the exclusions used in spending models with those used for benchmark intensity. The spending models and account-coverage ratio retain credit-card transfers, while the benchmark excludes them. The benchmark exclusion list also differs for income categories. Check which categories occur in the TRE data and assess possible double counting before interpreting spending.
- Review a non-positive focal-saving benchmark separately. The TOST script uses the absolute benchmark as its symmetric margin, while the bootstrap compares the observed indirect coefficient with the signed benchmark. A zero or unavailable TOST margin now stops the run instead of using an unrelated default.
- Use `sensitivity_uncat_threshold.csv`, `sensitivity_uncat_window_audit.csv`, and `sensitivity_uncat_model_status.csv` to review the 5%, 10%, 15%, and 20% uncategorized thresholds. Each threshold reselects participants and complete windows, reapplies the other eligibility rules and credit-card exclusion, and rebuilds controls, flying status, and P99 caps. Existing participants keep their main-analysis ESI scores; newly eligible participants with survey data are projected onto the main ESI factor and scale. The baseline sample, windows, and models must reproduce the main analysis or the run stops. A change from the previous export can reflect this corrected reselection as well as updated data.
- The optional upstream income-linkage filter is off by default. If enabled, its current rule retains participants with a missing income record in their selected months. Confirm that this is intended before using it.
- The current upstream pipeline applies the credit-card-transfer exclusion but does not produce a separate analysis across alternative credit-card thresholds. Agree on the intended comparison before claiming that such a sensitivity result is stable.

`main/main.tex` currently distinguishes the eligible and complete-case samples, but the interaction spending table in `SI/SI.tex` lists the eligible N in its model-N column. Resolve that discrepancy from the new model exports rather than replacing it with an assumed value.

## Compare with the previous run

From the project directory in a TRE terminal, replace both paths with the actual export directories:

```bash
Rscript R/compare_review_exports.R "/path/to/previous/output" "/path/to/current/output"
```

The script writes `review_export_comparison.csv` and `review_export_file_status.csv` to the current output directory. It reports numeric differences and percentage changes where the previous value is nonzero. Added rows, removed rows, missing files, duplicate keys, and incompatible schemas are flagged. A missing previous file is not evidence that a result is unchanged.

The comparison covers the listed aggregate exports, not every number in the manuscript or SI. Review the LaTeX text, tables, figure labels, and external reference values against the verified outputs separately. Agree on what constitutes a material change before interpreting the differences. Changes can result from the adapted loader, corrected threshold reselection, figure, bootstrap, or propensity-score sample alignment, as well as updated data.

Keep all outputs in the TRE until they pass the applicable disclosure review. In particular, do not release participant-level files such as `sampling_ipw_weights.csv` without approval. Aggregate tables can also contain small cells and require review.
