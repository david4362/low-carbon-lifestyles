# Konsumtionskollen

Analysis pipeline for the manuscript *"Low-carbon lifestyles show substantially lower emissions with no sign of rebound"*.

The project examines whether adopting low-carbon lifestyles — no car, no flying, or non-meat diet — reduces emissions not only directly but also indirectly through other consumption categories, and whether this indirect effect is moderated by environmental self-identity (ESI).

## Data

The analysis uses daily bank spending and emissions linked with survey responses and national registers. The real data remains in the secure research environment (TRE); it is not included in this repository. `R/10_load_data.R` sources the project-local `R/load_common_data.R`, then prepares the tables and dot-suffixed category names used by this pipeline. No separate TRE code directory is needed.

The shared loader reads the fixed raw files under `/safe/data/studie_konsumtion_och_attityder/data_raw`. Its main transaction input is `konsumtionskollen/full_data_norecats_filters_260121.dta`. The local copy at `R/load_common_data.R` is byte-identical to the workspace master at `scripts/load_common_data.R` and should be synced when that master changes. The loader constructs a large long transaction table before the project adapter releases it, so allow sufficient memory.

Key input objects expected after the data-loading step:

| Object | Description |
|---|---|
| `transactions` | Daily spending and emissions per participant, in wide category columns |
| `survey` | Latest survey response per participant, including the ESI items |
| `users` | Latest app profile per participant, joined to frame and register fields |
| `monthly_incomes` | Bank income aggregated by participant, month, and category |
| `sampling_frame` | First demographics record per participant for sampling-IPW robustness |

Static lookups: `broad-category.csv`, `broad-category-kr.csv`, `categories.csv`, `deso_2018_density.csv`.

## Pipeline overview

The pipeline is orchestrated by `R/master_analysis.R`, which sources all other scripts in sequence. All script names in the tables below are relative to `R/`; test scripts are in `R/tests/`. Run the commands below from the project root, where the lookup CSVs, outputs, and manuscript folders reside.

### Execution order

| Phase | Scripts |
|---|---|
| Foundation | `00_constants.R`, `01_utils.R`, `02_csv_table_png.R`, `load_common_data.R` |
| Loading, filtering & variables | `10_load_data.R`, `20_filter_data.R`, `25_sample_flow.R`, `30_stat_vars.R`, `32_apply_p99_caps.R`, `35_descriptives.R` |
| Main models & figures | `40_interactions.R`, `50_regressions.R`, `55_benchmark_baselines.R`, `58_waterfall_data.R`, `60_waterfall.R`, `70_S7.R` |
| Robustness & sensitivity | `80_deferred_consumption_tests.R`, `81_equivalence_income_tests.R`, `82_account_coverage.R`, `83_uncategorized_sensitivity.R`, `84_ipw_robustness.R`, `85_subgroup_sensitivity.R`, `86_p99_ladder.R`, `87_recategorized_robustness.R`, `88_green_sample.R`, `89_diet_definitions.R`, `B3_benchmark_bootstrap.R` |
| SI diagnostics, figures & audit | `90_SI.R`, `91_interaction_plot.R`, `92_category_decomposition_esi.R`, `93_si_figures.R`, `95_lifestyle_overlap.R`, `96_reviewer_audit.R` |

## File descriptions

### Foundation

| File | Purpose |
|---|---|
| `00_constants.R` | Single source of truth: category lists, lifestyle definitions, label maps, shared color palettes, default thresholds |
| `01_utils.R` | Reusable helpers: person-level aggregation, P99 target selection and winsorization, non-focal intensity helpers, robust regression (`fit_robust`), control-data builder, ESI construction |
| `02_csv_table_png.R` | Renders CSV output tables as PNG images for quick inspection |
| `05_preflight_check.R` | Verifies TRE data availability, required columns, and `sampling_frame` before a TRE run |
| `load_common_data.R` | Shared raw TRE reads, register joins, category renames, and aviation override |

### Pipeline steps (sourced in numerical order by `master_analysis.R`)

| File | Description |
|---|---|
| `10_load_data.R` | Sources the local shared loader and builds this project's views, or loads a local mock `.RData` |
| `20_filter_data.R` | Builds monthly spending/emissions and selects candidate participants and 12-month qualifying windows |
| `25_sample_flow.R` | Applies the credit-card-share exclusion and exports sequential inclusion counts (`sample_flow.csv`) |
| `30_stat_vars.R` | Builds ESI (factor analysis on 3 survey items), control variables, and lifestyle indicators (`no_car`, `no_flying`, `no_meat`) |
| `32_apply_p99_caps.R` | Caps annual person-category totals at the 99th percentile for `_other` and financial categories (`p99_cap_thresholds.csv`) |
| `35_descriptives.R` | Exports Table 1, control descriptives, ESI reliability diagnostics and histogram, and indirect-residual KS tests |
| `40_interactions.R` | Fits additive and ESI x lifestyle interaction models (3 lifestyles x {total, direct, indirect}) for CO2e and SEK with HC3 SEs |
| `50_regressions.R` | Per-category interaction regressions decomposing indirect effects across broad and leaf categories |
| `55_benchmark_baselines.R` | Computes the proportional re-spending benchmark (`rebound_benchmark.csv`) and non-adopter baseline footprints (`non_adopter_baselines.csv`) |
| `58_waterfall_data.R` | Computes waterfall direct/indirect components, HC3 linear-combination SEs, and plotting coordinates (`waterfall_*.csv`) |
| `60_waterfall.R` | Renders the waterfall figures (`Waterfall.png`, `Waterfall_pres_main.png`, `Waterfall_pres_esi.png`) from `58_waterfall_data.R` outputs |
| `70_S7.R` | Supplementary broad-category waterfall decomposition for CO2e and SEK |
| `80_deferred_consumption_tests.R` | Extended-window robustness: re-fits annualized models over all post-COVID months to test deferred consumption |
| `81_equivalence_income_tests.R` | Two one-sided equivalence (TOST) tests and income x lifestyle interaction models |
| `82_account_coverage.R` | Connected-account balance, adjusted models, account strata, and spending-to-income restrictions; exports model statuses and income-month coverage |
| `83_uncategorized_sensitivity.R` | Reselects participants and complete windows at each uncategorized threshold (5%–20%); checks baseline parity with the main analysis |
| `84_ipw_robustness.R` | Lifestyle inverse-probability weighting (`ipw_robustness.csv`) and sampling-frame representativeness IPW (`robustness_sampling_ipw*.csv`) |
| `85_subgroup_sensitivity.R` | Three-way interactions with income quartiles and major-city residence |
| `86_p99_ladder.R` | Five-specification P99 winsorization sensitivity ladder (`sensitivity_p99_ladder.csv`) |
| `87_recategorized_robustness.R` | Alternative transaction-file sensitivity check; warns when its source path matches the main non-recategorized transaction file |
| `88_green_sample.R` | Non-random green-oversample replication (`table5_esi_distribution_with_green.csv`, `robustness_green_sample*.csv`) |
| `89_diet_definitions.R` | Alternative meat-free diet definitions (`robustness_diet_*.csv`) |
| `B3_benchmark_bootstrap.R` | 2,000-resample household bootstrap propagating uncertainty in focal spending, non-focal intensity, and the indirect gap |
| `90_SI.R` | Supplementary residual diagnostics: split-violin plot, bootstrap CIs, and ESI-tetrile summary tables |
| `91_interaction_plot.R` | Continuous ESI interaction plot (adopter vs non-adopter predicted lines with HC3 CIs) |
| `92_category_decomposition_esi.R` | Category-level decomposition of indirect CO2e at high/low ESI — grouped bar chart |
| `93_si_figures.R` | Four supplementary forest/dot plots: main coefficients, threshold sensitivity, diet definitions, and robustness comparison |
| `95_lifestyle_overlap.R` | Eight-cell lifestyle overlap counts, major-city shares, and Venn diagram |
| `96_reviewer_audit.R` | Exports aggregate sample/model-N, missingness, benchmark-consistency, and spending-category audits |

### Orchestrator and standalone tools

| File | Purpose |
|---|---|
| `master_analysis.R` | Runs the numbered scripts in strict sequence, prints manuscript key numbers, renders CSV table PNGs, and optionally syncs exports to `results/` |
| `compare_review_exports.R` | Compares aggregate CSV exports between two output directories |
| `generate_synthetic_data.R` | Generates a synthetic `default_filter.RData` for local technical testing |

Exploratory scripts that are not part of the manuscript pipeline are stored under `archive/` (see `archive/README.md`).

## Key analytical concepts

- **Three low-carbon lifestyles**: `no_car` (car-free), `no_flying` (no air travel), `no_meat` (non-meat diet)
- **Direct vs indirect emissions**: Direct = focal domain (e.g., car transport for no_car); Indirect = everything else
- **ESI (Environmental Self-Identity)**: Standardised factor score from 3 survey items (Cronbach's alpha reported)
- **ESI x lifestyle interaction**: Tests whether high-ESI adopters show different indirect emission patterns than low-ESI adopters
- **P99 winsorization**: Caps person-category annual totals at the 99th percentile to control outliers
- **Re-spending benchmark**: Proportional re-spending counterfactual - predicts indirect emissions if saved money is spent at average non-adopter intensity

## Robustness checks

The pipeline includes extensive robustness tests:

1. **IPW robustness** (Step 6): Inverse-probability weighting for lifestyle selection
2. **Sampling IPW** (Step 6b): Weights for representativeness vs. the 80k random-invitation frame
3. **Proportional re-spending benchmark** (Step 7): Counterfactual rebound estimation
4. **Non-adopter baselines** (Step 7b): Predicted footprints at ESI = 0
5. **Income-quartile & urban/rural sensitivity** (Step 8): Three-way interactions
6. **Uncategorized-threshold sensitivity** (Step 9): Reselects participants and complete windows at thresholds from 5% to 20%, retaining the main-analysis ESI scale.
7. **P99 winsorization sensitivity ladder** (Step 9b): Compares no-capping through full-capping specifications
8. **Deferred-consumption tests** (Step 10): Extended observation window post-COVID
9. **Equivalence and income interactions** (Step 10c): TOST bounds and income-dependent lifestyle differences
10. **Connected-account coverage** (Step 10d): Account balance, adjusted models, account strata, and spending-to-income restrictions
11. **Transaction-classification robustness** (Step 11): The default source is the same non-recategorized file used by the main analysis. Step 11 also caps daily cells and does not apply the main aviation override, so it is not a comparison of distinct classifications.
12. **Green-sample replication** (Step 12): Non-random self-selected subsample
13. **Diet-definition robustness** (Step 13): Alternative diet group definitions
14. **SI residual diagnostics** (Step 14): Bootstrap CIs on residual sign shares

## How to run

### In the TRE (Trusted Research Environment)

Copy the whole project folder into a separate TRE working directory. In a fresh R session, run:

```r
options(lowcarbon.data_mode = "tre", lowcarbon.sync_results = FALSE)
source("R/05_preflight_check.R", keep.source = TRUE)
# If the preflight says GO:
source("R/master_analysis.R", keep.source = TRUE)
```

TRE mode reads the project-local loader and stops if a raw file is unavailable. The default `"auto"` mode uses the TRE when the study directory exists, and otherwise loads a local `.RData` file. Explicit `"mock"` mode always uses the local file. All outputs and figures are written to `output/`; setting `lowcarbon.sync_results = FALSE` leaves `results/` untouched.

The adapted loader has not been verified against the earlier TRE-only loader. See [`TRE_REVIEW_RUNBOOK.md`](TRE_REVIEW_RUNBOOK.md) for the input checks, output review, and comparison with the previous run.

`EXPORT_CSV_TABLES_AS_PNG` controls the rendering of CSV tables as PNG images.

### Locally (with mock data)

Ensure a `default_filter.RData` exists in `R/` or the project directory, then:

```r
options(lowcarbon.data_mode = "mock", lowcarbon.sync_results = FALSE)
source("R/master_analysis.R", keep.source = TRUE)
```

Set the `MOCK_DATA_FILE` environment variable to use a different local file. Mock mode never invokes the TRE loader.

#### Generating synthetic data

If you don't have access to the real data or `.RData` file, you can generate synthetic data:

```r
source("R/generate_synthetic_data.R")
```

This creates `default_filter.RData` for technical tests only. Do not interpret or report its outputs as study results. You can adjust `N_USERS` and `N_MONTHS` at the top of `R/generate_synthetic_data.R`.

### Individual steps

Individual scripts require the objects and exports created by their prerequisite steps. In particular, `R/60_waterfall.R` requires the additive and interaction model exports and the current `non_adopter_baselines.csv`. Run the master script to generate those inputs in the correct order.

## Required R packages

data.table, dplyr, stringr, tidyr, readr, haven, readxl, clock, collapse, zoo, lubridate, ggplot2, stargazer, broom, tidysdm, gt, boot, sandwich, lmtest, gridExtra, patchwork, psych

## Reviewer-tool checks

From the project directory, these checks exercise the loader and reviewer tools without TRE data. The loader test uses temporary synthetic raw-file fixtures and the project R packages:

```bash
Rscript R/tests/test_data_loader.R
Rscript R/tests/test_reviewer_audit.R
Rscript R/tests/test_review_comparison.R
Rscript R/tests/test_waterfall_coefficients.R
Rscript R/tests/test_residual_alignment.R
Rscript R/tests/test_uncategorized_reselection.R
```

They check code behavior only. They do not verify the real-data analyses or manuscript values.

## Outputs

All outputs are written to the `output/` directory (or `output/mock/` in mock mode). Key files include:

- **Regression tables**: `interaction regressions {co2e,kr}.{csv,txt}`, `category regression {co2e,kr}.csv`
- **Main figures**: `Waterfall.png`, `Waterfall_pres_main.png`, `Waterfall_pres_esi.png`
- **SI figures**: `S7 detailed {co2e,kr}.png`, `Residuals distribution*.png`, `si_forest_*.png`, `interaction_plot.png`, `category_decomposition_esi.png`
- **Descriptive tables**: `table1_continuous.csv`, `table1_categorical.csv`, `sample_flow.csv`
- **Robustness outputs**: `ipw_robustness.csv`, `robustness_sampling_ipw*.csv`, `rebound_benchmark.csv`, `benchmark_bootstrap.csv`, `sensitivity_*.csv`, `deferred_consumption_extended_window.csv`, `robustness_green_sample.csv`, `robustness_recategorized.csv`, `robustness_diet_definitions.csv`
- **Reviewer audits**: `account_coverage_model_status.csv`, `account_coverage_income_months.csv`, `review_sample_model_audit.csv`, `review_model_missingness.csv`, `review_benchmark_components.csv`, `review_spending_category_audit.csv`, `sensitivity_uncat_window_audit.csv`, and `sensitivity_uncat_model_status.csv`. The comparison script also creates `review_export_comparison.csv` and `review_export_file_status.csv` when both run directories are supplied.

## Manuscript files

This repository includes the complete LaTeX source files for the manuscript and supplementary information:

| File | Location | Description |
|---|---|---|
| Main manuscript | `main/main.tex` | Full manuscript with abstract, main results, discussion, methods, and references |
| Supplementary Information | `SI/SI.tex` | 15 supplementary sections (S1-S15) with extended methods, robustness checks, and sensitivity analyses |
| Bibliography | `main/references.bib`, `SI/references.bib` | Bibliographies for main text and SI (identical copies) |
| Figures | `results/` | 10 PNG figures embedded in the LaTeX files (see table below) |

### Building the PDF

To compile the manuscript locally, use `latexmk`:

```bash
cd main && latexmk -pdf main.tex
cd ../SI && latexmk -pdf SI.tex
```

### Included figures

| Figure | File | Location | Description |
|---|---|---|---|
| Main Fig 1 | `Waterfall_pres_main.png` | main | Direct and indirect emission differences with the re-spending benchmark |
| Main Fig 2 | `Residuals distribution.png` | main | Distributional (split-violin) analysis of indirect residuals |
| Main Fig 3 | `Waterfall_pres_esi.png` | main | ESI stratification of the indirect emission pattern |
| Main Fig 4 | `category_decomposition_esi.png` | main & SI | Category-level decomposition of indirect differences by ESI |
| ESI distribution | `esi_distribution.png` | SI | Distribution of environmental self-identity in sample |
| SI Threshold sensitivity | `si_threshold_sensitivity.png` | SI | Robustness to uncategorized spending threshold |
| SI Forest (diet) | `si_forest_diet.png` | SI | Diet definition robustness |
| SI Forest (main) | `si_forest_main.png` | SI | Main coefficients with 95% CIs |
| SI Interaction plot | `interaction_plot.png` | SI | Predicted emissions across ESI gradient |
| SI Forest (robustness) | `si_forest_robustness.png` | SI | Robustness comparison across estimation strategies |