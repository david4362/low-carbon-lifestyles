# Estimate bootstrap standard errors and 90% confidence intervals for the
# proportional re-spending benchmark and observed indirect-emission gap
# (2,000 household resamples). Writes `benchmark_bootstrap.csv` to `output`.
#
# Unit of observation:
#   - `person`: one row per analytical participant
#   - `summary_tbl`: one row per lifestyle

local({
  # Restore `.Random.seed` on exit so later scripts keep their RNG stream.
  previous_seed = if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    get(".Random.seed", envir = .GlobalEnv)
  } else {
    NULL
  }
  on.exit(
    if (is.null(previous_seed)) rm(".Random.seed", envir = .GlobalEnv)
    else assign(".Random.seed", previous_seed, envir = .GlobalEnv),
    add = TRUE
  )
  set.seed(20260929)

  # Combine the capped spending, emissions, and non-focal intensity tables from
  # `40_interactions.R` and `55_benchmark_baselines.R`.
  spending  = as.data.frame(lm_data_kr)
  emissions = as.data.frame(lm_data[, c("aid", paste0("indirect_", LIFESTYLES))])
  names(emissions) <- c("aid", paste0("emissions_indirect_", LIFESTYLES))
  intensity_columns = c(
    "aid",
    paste0("indirect_", c("car", "flying", "meat"), "_kr"),
    paste0("indirect_", c("car", "flying", "meat"), "_co2e")
  )
  intensity = as.data.frame(intensity_data[, intensity_columns])

  person = merge(spending, emissions, by = "aid", all.x = TRUE, sort = FALSE)
  person = merge(person, intensity, by = "aid", all.x = TRUE, sort = FALSE)

  one_gap = function(data, lifestyle) {
    term             = paste0(lifestyle, "TRUE")
    predictors       = c("esi", lifestyle, ctrl_vars)
    focal_model      = lm(reformulate(predictors, response = paste0("direct_", lifestyle)), data = data)
    indirect_model   = lm(reformulate(predictors, response = paste0("emissions_indirect_", lifestyle)), data = data)
    direct_saving    = -unname(coef(focal_model)[[term]])
    observed         =  unname(coef(indirect_model)[[term]])

    non_adopters     = data[!is.na(data[[lifestyle]]) & !data[[lifestyle]], , drop = FALSE]
    suffix           = sub("no_", "", lifestyle)
    intensity_value  = sum(non_adopters[[paste0("indirect_", suffix, "_co2e")]]) /
      sum(non_adopters[[paste0("indirect_", suffix, "_kr")]])
    benchmark        = direct_saving * intensity_value
    c(direct_saving = direct_saving, intensity = intensity_value,
      benchmark = benchmark, observed = observed, gap = observed - benchmark)
  }

  # Verify that the point-estimate helper reproduces `rebound_benchmark.csv`
  # before running 2,000 bootstrap iterations.
  point = t(vapply(LIFESTYLES, function(lf) one_gap(person, lf), numeric(5)))
  for (lifestyle in LIFESTYLES) {
    exported = benchmark_table[benchmark_table$Lifestyle == lifestyle, , drop = FALSE]
    matches  = isTRUE(all.equal(unname(round(point[lifestyle, "direct_saving"])), exported$Direct_saving_SEK)) &&
      isTRUE(all.equal(unname(round(point[lifestyle, "benchmark"])),     exported$Predicted_rebound_kg)) &&
      isTRUE(all.equal(unname(round(point[lifestyle, "observed"])),      exported$Observed_indirect_kg))
    if (!matches) stop("Bootstrap inputs do not reproduce the main benchmark for ", lifestyle, ".")
  }

  iterations = 2000L
  draws = setNames(vector("list", length(LIFESTYLES)), LIFESTYLES)
  for (lifestyle in LIFESTYLES) {
    draws[[lifestyle]] <- matrix(
      NA_real_, iterations, 5,
      dimnames = list(NULL, c("direct_saving", "intensity", "benchmark", "observed", "gap"))
    )
  }

  # Resample participants with replacement; catch draws where a rare factor
  # level vanishes and report usable draw counts in `valid_gap_iterations`.
  for (b in seq_len(iterations)) {
    resample = person[sample(nrow(person), replace = TRUE), , drop = FALSE]
    for (lifestyle in LIFESTYLES) {
      draws[[lifestyle]][b, ] <- tryCatch(one_gap(resample, lifestyle),
                                          error = function(e) rep(NA_real_, 5))
    }
  }

  summaries = lapply(LIFESTYLES, function(lifestyle) {
    gap       = draws[[lifestyle]][, "gap"]
    benchmark = draws[[lifestyle]][, "benchmark"]
    observed  = draws[[lifestyle]][, "observed"]
    gap       = gap[is.finite(gap)]
    benchmark = benchmark[is.finite(benchmark)]
    observed  = observed[is.finite(observed)]
    data.frame(
      lifestyle            = lifestyle,
      bootstrap_iterations = iterations,
      valid_gap_iterations = length(gap),
      benchmark_kg         = round(point[lifestyle, "benchmark"], 1),
      benchmark_se         = round(sd(benchmark), 1),
      observed_kg          = round(point[lifestyle, "observed"], 1),
      observed_se          = round(sd(observed), 1),
      gap_kg               = round(point[lifestyle, "gap"], 1),
      gap_se               = round(sd(gap), 1),
      gap_ci_lo            = round(quantile(gap, 0.05), 1),
      gap_ci_hi            = round(quantile(gap, 0.95), 1),
      p_exclude            = round(mean(gap >= 0), 4)
    )
  })
  summary_tbl = do.call(rbind, summaries)
  write.csv(summary_tbl, file.path(output, "benchmark_bootstrap.csv"), row.names = FALSE)
  if (any(summary_tbl$valid_gap_iterations < iterations)) {
    warning("Some benchmark bootstrap iterations failed; see benchmark_bootstrap.csv.")
  }
  cat("  Saved: benchmark_bootstrap.csv\n")
})
