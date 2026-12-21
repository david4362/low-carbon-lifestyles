# Konsumtionskollen

Analysis pipeline for the manuscript *"Low-carbon lifestyles show substantially lower emissions with no sign of rebound"*.

The project examines whether adopting low-carbon lifestyles (car-free, flight-free, or meat-free) reduces emissions not only directly but also indirectly through other consumption categories, and whether this indirect effect is moderated by environmental self-identity (ESI).

## Data

The analysis uses daily bank spending and emissions linked with survey responses and national registers. The real data remain in the secure research environment (TRE) and are not included in this repository. `R/10_load_data.R` is a single self-contained loader that reads the fixed raw TRE files under `/safe/data/studie_konsumtion_och_attityder/data_raw`, deduplicates app profiles and survey responses, joins SCB register fields, applies the canonical aviation emission-intensity override (`AVIATION_CO2E_PER_SEK` in `R/00_constants.R`), and writes processed Parquet tables to `cache/`. No separate shared loader or external TRE code directory is needed.

Key input objects expected after the data-loading step:

| Object | Description |
|---|---|
| `transactions` | Daily spending and emissions per participant, in wide dot-suffixed category columns (`full_data_prerecats_postt_260121.dta`) |
| `survey` | Latest submitted pre-treatment survey response per participant, preferring complete ESI items |
| `users` | Latest dated app profile per participant, joined to sampling-frame demographics and SCB education and density |
| `monthly_incomes` | Bank income aggregated by participant, calendar month, and category (fallback when SCB income is absent, and account-coverage checks) |
| `scb_incomes` | Annual SCB LISA disposable income (`DispInk04 * 100`, SEK/yr) per participant and year (`2018`–`2023`) |
| `sampling_frame` | First demographics record per participant for sampling-IPW robustness |

Static lookups at the project root: `broad-category.csv`, `broad-category-kr.csv`, `categories.csv`, `deso_2018_density.csv`.

## Repository layout

`R/` contains only the stand-alone manuscript analysis pipeline executed by `R/master_analysis.R`. Everything not used in the manuscript pipeline (synthetic data generation, TRE preflight checks, export comparison, and unit/contract tests) lives in `tools/` (see `tools/README.md`). Archived exploratory scripts live in `archive/` (see `archive/README.md`).

## Pipeline overview

The pipeline is orchestrated by `R/master_analysis.R`, which sources every numbered script in `R/` in strict ascending numerical order (`00` through `96`). Run all commands from the project root, where the lookup CSVs, `cache/`, `output/`, `results/`, and manuscript folders reside.

### Execution order

| Phase | Scripts (under `R/`) |
|---|---|
| Foundation | `00_constants.R`, `01_run_logging.R`, `02_utils.R`, `03_csv_table_png.R` |
| Loading, filtering & variables | `10_load_data.R` or `11_read_cache.R` (`12_load_mock.R` replaces both in local mock runs), `20_filter_data.R`, `25_sample_flow.R`, `30_stat_vars.R`, `32_apply_p99_caps.R`, `35_descriptives.R` |
| Main models, benchmarks & figures | `40_interactions.R`, `50_regressions.R`, `55_benchmark_baselines.R`, `56_benchmark_bootstrap.R`, `58_waterfall_data.R`, `60_waterfall.R`, `70_category_waterfalls.R` |
| Robustness & sensitivity | `80_deferred_consumption_tests.R`, `81_equivalence_income_tests.R`, `82_account_coverage.R`, `83_uncategorized_sensitivity.R`, `84_ipw_robustness.R`, `85_subgroup_sensitivity.R`, `86_p99_ladder.R`, `87_recategorized_robustness.R`, `88_green_sample.R`, `89_diet_definitions.R` |
| SI diagnostics, figures & audit | `90_si_residuals.R`, `91_interaction_plot.R`, `92_category_decomposition_esi.R`, `93_si_figures.R`, `95_lifestyle_overlap.R`, `96_reviewer_audit.R` |

## File descriptions

### Pipeline orchestrator and numbered scripts (`R/`)

| File | Description |
|---|---|
| `master_analysis.R` | Runs the numbered scripts in strict numerical order, creates a timestamped `output/` directory and `run.log`, renders CSV tables to PNGs, and optionally syncs exports to `results/` |
| `00_constants.R` | Single source of truth: TRE paths, cache filenames, `LISA_INCOME_YEARS`, `AVIATION_CO2E_PER_SEK`, category lists, lifestyle definitions, label maps, shared color palettes, and analytical thresholds |
| `01_run_logging.R` | Creates unique timestamped run directories and records console output, conditions, step boundaries, and script checksums |
| `02_utils.R` | Reusable helpers: person-level aggregation, P99 target selection and winsorization, non-focal intensity helpers, uncategorized-window selector, window-weighted SCB income helper with bank fallback (`compute_window_income`), HC3 regression (`fit_robust`), control-data builder, and ESI construction/projection |
| `03_csv_table_png.R` | Renders CSV output tables as PNG images for quick inspection |
| `10_load_data.R` | Self-contained data loader: reads raw TRE files (including LISA 2018–2023 `DispInk04`), deduplicates and joins tables, applies the aviation override, and writes `cache/`. It loads only the real TRE data |
| `11_read_cache.R` | Restores the six processed TRE tables from `cache/` and reloads the category lookup CSVs |
| `12_load_mock.R` | Local pipeline tests only: loads the synthetic `default_filter.RData` in place of the TRE data, applies the aviation override, and reloads the category lookup CSVs. `master_analysis.R` sources it instead of `10_load_data.R` or `11_read_cache.R` in mock mode |
| `20_filter_data.R` | Aggregates daily transactions to monthly spending and emissions and applies the analytical inclusion criteria (including a matched DeSO population density and observed SCB or bank income) and 12-month window selection |
| `25_sample_flow.R` | Applies the credit-card-transfer exclusion (>30% share) and exports sequential inclusion counts (`sample_flow.csv`) |
| `30_stat_vars.R` | Builds ESI (factor analysis on 3 survey items), control variables (linear mean-centered monthly income without a missingness dummy), and lifestyle indicators (`no_car`, `no_flying`, `no_meat`) |
| `32_apply_p99_caps.R` | Caps annual person-category totals at the 99th percentile for `_other` and financial categories (`p99_cap_thresholds.csv`) |
| `35_descriptives.R` | Exports Table 1, control descriptives, `income_source_audit.csv`, ESI reliability diagnostics and histogram, and indirect-residual KS tests |
| `40_interactions.R` | Fits additive and ESI x lifestyle interaction models (3 lifestyles x {total, direct, indirect}) for CO2e and SEK with HC3 SEs and formatted stargazer text tables |
| `50_regressions.R` | Per-category interaction regressions decomposing indirect effects across broad and leaf categories |
| `55_benchmark_baselines.R` | Computes the proportional re-spending benchmark (`rebound_benchmark.csv`) and non-adopter baseline footprints (`non_adopter_baselines.csv`) |
| `56_benchmark_bootstrap.R` | 2,000-resample household bootstrap propagating uncertainty in focal spending, non-focal intensity, and the indirect gap (`benchmark_bootstrap.csv`) |
| `58_waterfall_data.R` | Computes waterfall direct/indirect components, HC3 linear-combination SEs, and plotting coordinates (`waterfall_*.csv`) |
| `60_waterfall.R` | Renders the waterfall figures (`Waterfall.png`, `Waterfall_pres_main.png`, `Waterfall_pres_esi.png`) from `58_waterfall_data.R` outputs |
| `70_category_waterfalls.R` | Supplementary broad-category waterfall decomposition for CO2e and SEK (`S7 detailed {co2e,kr}.png`) |
| `80_deferred_consumption_tests.R` | Extended-window robustness: re-fits annualized models over all post-COVID months to test deferred consumption |
| `81_equivalence_income_tests.R` | Two one-sided equivalence (TOST) tests and income x lifestyle interaction models |
| `82_account_coverage.R` | Connected-account balance, adjusted models, account strata, and spending-to-income restrictions; exports model statuses and income-month coverage |
| `83_uncategorized_sensitivity.R` | Reselects participants and complete 12-month windows at each uncategorized threshold (5%–20%) and checks baseline parity with the main analysis |
| `84_ipw_robustness.R` | Lifestyle inverse-probability weighting (`ipw_robustness.csv`) and sampling-frame representativeness IPW (`robustness_sampling_ipw*.csv`) |
| `85_subgroup_sensitivity.R` | Three-way interactions with income quartiles and major-city residence |
| `86_p99_ladder.R` | Five-specification P99 winsorization sensitivity ladder (`sensitivity_p99_ladder.csv`) |
| `87_recategorized_robustness.R` | Non-recategorized transaction-file robustness check (`full_data_norecats_filters_260121.dta`) with a separate Parquet cache, the aviation override, and annual P99 caps |
| `88_green_sample.R` | Non-random green-oversample replication (`table5_esi_distribution_with_green.csv`, `robustness_green_sample*.csv`) |
| `89_diet_definitions.R` | Alternative meat-free diet definitions (`robustness_diet_*.csv`) |
| `90_si_residuals.R` | Supplementary residual diagnostics: split-violin plot, bootstrap CIs, and ESI-tetrile summary tables |
| `91_interaction_plot.R` | Continuous ESI interaction plot (adopter vs non-adopter predicted lines with HC3 95% CIs) |
| `92_category_decomposition_esi.R` | Category-level decomposition of indirect CO2e at high/low ESI — grouped bar chart |
| `93_si_figures.R` | Four supplementary forest/dot plots: main coefficients, threshold sensitivity, diet definitions, and robustness comparison |
| `95_lifestyle_overlap.R` | Eight-cell lifestyle overlap counts, major-city shares, and Venn diagram |
| `96_reviewer_audit.R` | Exports aggregate sample/model-N, missingness, benchmark-consistency, and spending-category audits |

### Support tools and tests (`tools/`)

| File | Purpose |
|---|---|
| `tools/preflight_check.R` | Verifies TRE data availability, required columns, and `sampling_frame` before a TRE run |
| `tools/compare_review_exports.R` | Compares aggregate CSV exports between two output directories |
| `tools/generate_synthetic_data.R` | Generates a synthetic `default_filter.RData` for local technical testing |
| `tools/tests/test_*.R` | Seven contract and unit tests for the loader, logging, reselection, waterfall calculations, residual alignment, reviewer audit, and export comparator |

## Key analytical concepts

- **Three low-carbon lifestyles**: `no_car` (car-free), `no_flying` (flight-free), `no_meat` (meat-free diet)
- **Direct vs indirect emissions**: Direct = focal domain (e.g., car transport for `no_car`); Indirect = all remaining categories
- **ESI (Environmental Self-Identity)**: Standardised factor score from 3 survey items (Cronbach's alpha reported)
- **ESI x lifestyle interaction**: Tests whether high-ESI adopters show different indirect emission patterns than low-ESI adopters
- **P99 winsorization**: Caps person-category annual totals at the 99th percentile for `*_other` and financial categories
- **Re-spending benchmark**: Proportional re-spending counterfactual predicting indirect emissions if saved focal spending is spent at average non-adopter carbon intensity

## How to run

### In the TRE (Trusted Research Environment)

Copy the project folder into a separate TRE working directory. In a fresh R session from the project root, run:

```r
options(lowcarbon.data_mode = "tre", lowcarbon.sync_results = FALSE)
source("tools/preflight_check.R", keep.source = TRUE)
# If the preflight says GO:
source("R/master_analysis.R", keep.source = TRUE)
```

TRE mode reads a completed cache from `cache/` when available. Otherwise, `R/10_load_data.R` reads the raw TRE files, writes `cache/`, and stops if a required raw file is unavailable. The default `"auto"` mode uses the TRE when `TRE_ROOT` exists and otherwise runs `R/12_load_mock.R`, which loads a local synthetic `.RData` file. Explicit `"mock"` mode always runs `R/12_load_mock.R` and never reads or writes `cache/`. Each run writes to a new timestamped directory under `output/`. Set `lowcarbon.sync_results = FALSE` to leave `results/` untouched.

See [`TRE_REVIEW_RUNBOOK.md`](TRE_REVIEW_RUNBOOK.md) for preflight checks, output review, and export comparison instructions.

### Processed-data caches

Parquet cache files live in `cache/` at the project root (sibling of `R/` and `output/`). When all six main cache files (`transactions.parquet`, `users.parquet`, `survey.parquet`, `monthly_incomes.parquet`, `scb_incomes.parquet`, and `sampling_frame.parquet`) exist in `cache/` in TRE or auto-TRE mode, `R/master_analysis.R` and `tools/preflight_check.R` run `R/11_read_cache.R` instead of `R/10_load_data.R`. Step 87 caches its processed alternative transaction table in the same `cache/` directory as `transactions_norecats.parquet`. Delete the corresponding `.parquet` file(s) (or remove `cache/`) to force a rebuild after changing raw inputs or loader code.

**Caches contain participant-level study data.** Keep `cache/` inside the TRE. Do not commit, sync, export, or send cached files to an LLM service.

### Locally (with synthetic data)

Generate a local synthetic `default_filter.RData` for technical verification only (do not interpret or report its outputs as study results):

```r
source("tools/generate_synthetic_data.R")
options(lowcarbon.data_mode = "mock", lowcarbon.sync_results = FALSE)
source("R/master_analysis.R", keep.source = TRUE)
```

In mock mode, `R/master_analysis.R` sources `R/12_load_mock.R` instead of the TRE loader `R/10_load_data.R`. Set the `MOCK_DATA_FILE` environment variable to point to a different `.RData` path.

## Required R packages

data.table, dplyr, stringr, tidyr, haven, readxl, arrow, clock, collapse, zoo, lubridate, ggplot2, stargazer, tidysdm, gt, boot, sandwich, lmtest, gridExtra, patchwork, psych

## Contract and unit tests

Run from the project root without TRE data:

```bash
Rscript tools/tests/test_data_loader.R
Rscript tools/tests/test_run_logging.R
Rscript tools/tests/test_reviewer_audit.R
Rscript tools/tests/test_review_comparison.R
Rscript tools/tests/test_waterfall_coefficients.R
Rscript tools/tests/test_residual_alignment.R
Rscript tools/tests/test_uncategorized_reselection.R
```

They check code behavior only and do not verify real-data analyses or manuscript values.

## Outputs

Each analysis run creates `output/YYYY-MM-DD-HHMMSS/` (adding `-01`, `-02`, ... on same-second collisions) containing all tables, figures, and `run.log`. Preflight writes `preflight.log` to its own timestamped directory under `output/`.

**Logs are not automatically safe to export.** Console output and error messages can contain study results, small cells, participant identifiers, or private paths. Review and redact logs under TRE disclosure rules before exporting or sharing them.

Key analysis files include:

- **Regression tables**: `interaction regressions {co2e,kr}.{csv,txt}`, `additive regressions {co2e,kr}.{csv,txt}`, `esi marginal effects {co2e,kr}.csv`, `category regression {co2e,kr}.csv`
- **Main figures**: `Waterfall.png`, `Waterfall_pres_main.png`, `Waterfall_pres_esi.png`, `Residuals distribution.png`, `category_decomposition_esi.png`
- **SI figures**: `S7 detailed {co2e,kr}.png`, `esi_distribution.png`, `si_forest_*.png`, `si_threshold_sensitivity.png`, `interaction_plot.png`, `lifestyle_overlap_venn.png`
- **Descriptive tables**: `table1_continuous.csv`, `table1_categorical.csv`, `table4_controls_descriptives.csv`, `income_source_audit.csv`, `sample_flow.csv`
- **Robustness outputs**: `ipw_robustness.csv`, `robustness_sampling_ipw*.csv`, `rebound_benchmark.csv`, `benchmark_bootstrap.csv`, `sensitivity_*.csv`, `deferred_consumption_extended_window.csv`, `equivalence_tests.csv`, `income_lifestyle_interactions.csv`, `robustness_green_sample*.csv`, `robustness_recategorized*.csv`, `robustness_diet_definitions*.csv`
- **Reviewer audits**: `account_coverage_*.csv`, `review_sample_model_audit.csv`, `review_model_missingness.csv`, `review_benchmark_components.csv`, `review_spending_category_audit.csv`, `sensitivity_uncat_window_audit.csv`, and `sensitivity_uncat_model_status.csv`

## Manuscript files

| File | Location | Description |
|---|---|---|
| Main manuscript | `main/main.tex` | Full manuscript with abstract, main results, discussion, methods, and references |
| Supplementary Information | `SI/SI.tex` | 15 supplementary sections (S1-S15) with extended methods, robustness checks, and sensitivity analyses |
| Bibliography | `main/references.bib`, `SI/references.bib` | Bibliographies for main text and SI |
| Figures | `results/` | 10 PNG figures embedded in the LaTeX files |

To compile the manuscript locally:

```bash
cd main && latexmk -pdf main.tex
cd ../SI && latexmk -pdf SI.tex
```
