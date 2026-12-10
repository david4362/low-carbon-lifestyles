# Compute the proportional re-spending benchmark and non-adopter baseline
# footprints from the main regression exports and capped participant tables.
# Writes `rebound_benchmark.csv` and `non_adopter_baselines.csv` to `output`,
# and retains `intensity_data` and `benchmark_table` in memory for
# `60_waterfall.R`, `B3_benchmark_bootstrap.R`, and `96_reviewer_audit.R`.
#
# Unit of observation:
#   - `intensity_data`: one row per analytical participant
#   - `benchmark_table`, `non_adopter_baselines`: one row per lifestyle

.read_headline_coefs <- function(value) {
  add_path <- file.path(output, sprintf("additive regressions %s.csv", value))
  int_path <- file.path(output, sprintf("interaction regressions %s.csv", value))
  path <- if (file.exists(add_path)) add_path else int_path
  if (!file.exists(add_path)) {
    cat(sprintf("  NOTE: additive regressions %s.csv not found; using interaction coefficients for benchmark\n", value))
  }
  read.csv(path) |> select(-any_of("X"))
}
lm_coefs_co2e <- .read_headline_coefs("co2e")
lm_coefs_kr   <- .read_headline_coefs("kr")

.coef_pull <- function(df, model_pat) {
  df |>
    filter(grepl(model_pat, model_name),
           grepl("no_car|no_flying|no_meat", term),
           !grepl("esi", term)) |>
    mutate(lifestyle = case_when(grepl("car",    term) ~ "no_car",
                                 grepl("flying", term) ~ "no_flying",
                                 grepl("meat",   term) ~ "no_meat"))
}

direct_kr_reduction <- .coef_pull(lm_coefs_kr,   "Direct")
indirect_co2e_obs   <- .coef_pull(lm_coefs_co2e, "Indirect")

intensity_data <- compute_indirect_intensity_data(selected_emissions, selected_spending, target_data)

benchmark_table <- data.frame()
for (lf in LIFESTYLES) {
  intensity <- compute_non_focal_intensity(intensity_data, lf, adopter = FALSE)
  dv   <- direct_kr_reduction |> filter(lifestyle == lf) |> pull(estimate)
  ov   <- indirect_co2e_obs   |> filter(lifestyle == lf) |> pull(estimate)
  ds   <- if (length(dv) > 0) -dv[[1]] else NA_real_
  obs  <- if (length(ov) > 0) ov[[1]] else NA_real_
  pred <- ds * intensity
  benchmark_table <- rbind(benchmark_table, data.frame(
    Lifestyle             = lf,
    Direct_saving_SEK     = round(ds, 0),
    CO2e_per_SEK_indirect = round(intensity, 4),
    Predicted_rebound_kg  = round(pred, 0),
    Observed_indirect_kg  = round(obs, 0),
    Gap_kg                = round(obs - pred, 0)
  ))
  cat(sprintf("  %s: direct %d SEK | benchmark %+d kg | observed %+d kg | gap %+d kg\n",
              lf, round(ds), round(pred), round(obs), round(obs - pred)))
}
write.csv(benchmark_table, file.path(output, "rebound_benchmark.csv"), row.names = FALSE)
cat("  Saved: rebound_benchmark.csv\n")

# Compute raw and model-predicted baseline footprints for non-adopters at
# zero environmental self-identity.
lifestyle_map <- list(
  no_car    = list(label = "Car owners",  model = "Total emissions Car ownership"),
  no_flying = list(label = "Flyers",      model = "Total emissions Air travel"),
  no_meat   = list(label = "Meat eaters", model = "Total emissions Diet")
)

.typical_row <- function(model) {
  mf    <- model$model
  rsp   <- all.vars(formula(model))[1]
  preds <- setdiff(names(mf), rsp)
  out <- lapply(preds, function(nm) {
    v <- mf[[nm]]
    if      (is.factor(v))    factor(levels(v)[1], levels = levels(v))
    else if (is.logical(v))   FALSE
    else if (is.character(v)) sort(unique(v))[1]
    else                      mean(v, na.rm = TRUE)
  })
  names(out) <- preds
  as.data.frame(out, stringsAsFactors = FALSE)
}

person_totals <- aggregate_person_co2e(selected_emissions) |>
  transmute(aid, annual_co2e = total)
non_adopter_baselines <- data.frame()

for (lf in names(lifestyle_map)) {
  info    <- lifestyle_map[[lf]]
  na_data <- person_totals |>
    left_join(target_data |> select(aid, all_of(lf)), by = "aid") |>
    filter(.data[[lf]] == FALSE)
  raw_mean <- mean(na_data$annual_co2e, na.rm = TRUE)
  mod      <- lm_models[[info$model]]
  pred_row <- .typical_row(mod)
  if (lf %in% names(pred_row))    pred_row[[lf]] <- FALSE
  if ("esi" %in% names(pred_row)) pred_row[["esi"]] <- 0
  pm <- predict(mod, newdata = pred_row)[[1]]
  non_adopter_baselines <- rbind(non_adopter_baselines, data.frame(
    lifestyle           = lf,
    group_label         = info$label,
    n                   = nrow(na_data),
    raw_mean_co2e       = round(raw_mean, 0),
    predicted_mean_co2e = round(pm, 0),
    predicted_co2e_t    = pm / 1000
  ))
  cat(sprintf("  %s (N=%d): raw %d kg, predicted at ESI=0 = %d kg (%.1ft)\n",
              info$label, nrow(na_data), round(raw_mean), round(pm), pm / 1000))
}
write.csv(non_adopter_baselines,
          file.path(output, "non_adopter_baselines.csv"), row.names = FALSE)
cat("  Saved: non_adopter_baselines.csv\n\n")
rm(.read_headline_coefs, .coef_pull, .typical_row, person_totals,
   lm_coefs_co2e, lm_coefs_kr, direct_kr_reduction, indirect_co2e_obs,
   lifestyle_map)
