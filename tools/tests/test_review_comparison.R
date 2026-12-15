root <- tempfile("review-comparison-")
dir.create(root)
old <- file.path(root, "old")
new <- file.path(root, "new")
dir.create(old)
dir.create(new)
write.csv(data.frame(Filter = c("eligible", "removed"), N_remaining = c(4, 3)),
          file.path(old, "sample_flow.csv"), row.names = FALSE)
write.csv(data.frame(Filter = c("eligible", "added"), N_remaining = c(5, 2)),
          file.path(new, "sample_flow.csv"), row.names = FALSE)
write.csv(data.frame(Lifestyle = character(), Predicted_rebound_kg = numeric()),
          file.path(old, "rebound_benchmark.csv"), row.names = FALSE)
write.csv(data.frame(Lifestyle = character(), Predicted_rebound_kg = numeric()),
          file.path(new, "rebound_benchmark.csv"), row.names = FALSE)
write.csv(data.frame(group = c("duplicate", "duplicate"), N = c(1, 2)),
          file.path(old, "lifestyle_overlap_summary.csv"), row.names = FALSE)
write.csv(data.frame(group = "duplicate", N = 1),
          file.path(new, "lifestyle_overlap_summary.csv"), row.names = FALSE)
# Include a table written with default row names (empty first header) to mirror
# `40_interactions.R` exports when read with `check.names = FALSE`.
write.csv(data.frame(model_name = "Total emissions Diet", term = "no_meatTRUE", estimate = -100),
          file.path(old, "additive regressions co2e.csv"), row.names = TRUE)
write.csv(data.frame(model_name = "Total emissions Diet", term = "no_meatTRUE", estimate = -105),
          file.path(new, "additive regressions co2e.csv"), row.names = TRUE)
script <- normalizePath(file.path("tools", "compare_review_exports.R"))
result <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(script), shQuote(old), shQuote(new)),
                  stdout = TRUE, stderr = TRUE)
if (!is.null(attr(result, "status"))) stop(paste(result, collapse = "\n"))
comparison <- read.csv(file.path(new, "review_export_comparison.csv"))
status <- read.csv(file.path(new, "review_export_file_status.csv"))
stopifnot(any(comparison$status == "changed"), any(comparison$status == "added"),
          any(comparison$status == "removed"), any(status$status == "duplicate_keys"),
          any(status$status == "missing_both"),
          status$status[status$file == "additive regressions co2e.csv"] == "compared",
          any(comparison$file == "additive regressions co2e.csv" & comparison$status == "changed"))
unlink(root, recursive = TRUE)
cat("Comparison helper checks passed.\n")
