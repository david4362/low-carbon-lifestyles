# Support tools and tests

Files in this directory are **not** part of the manuscript analysis pipeline (`R/`). They are kept separate so that `R/` and the lookup CSVs can be published stand-alone.

| Path | Purpose |
|---|---|
| `generate_synthetic_data.R` | Generates a synthetic `default_filter.RData` for local technical testing without TRE microdata (loaded by `R/12_load_mock.R` in mock mode) |
| `preflight_check.R` | Pre-run TRE check verifying raw files, parquet cache, required columns, and `sampling_frame` before running `R/master_analysis.R` |
| `compare_review_exports.R` | Compares aggregate CSV exports between two timestamped output directories |
| `tests/` | Contract and unit tests (`test_*.R`) for the loader, logging, reselection, waterfall calculations, residual alignment, reviewer audit, and export comparator |

Run all commands from the project root:

```bash
Rscript tools/generate_synthetic_data.R
Rscript tools/compare_review_exports.R "<previous-output-dir>" "<current-output-dir>"
for t in tools/tests/test_*.R; do Rscript "$t"; done
```
