# Fit the main additive and ESI x lifestyle interaction models for emissions
# and spending. Exports formatted stargazer text tables, CSV coefficient tables,
# and ESI marginal effects to `output`.
#
# Unit of observation:
#   - `lm_data`, `lm_data_kr`: one row per analytical participant (12-month sums)

suppressPackageStartupMessages({
  library(dplyr)
  library(stargazer)
  library(sandwich)
  library(lmtest)
})

lm_data    = aggregate_person_co2e(selected_emissions) |> left_join(target_data, by = "aid")
lm_data_kr = aggregate_person_kr(selected_spending, drop_non_cost = TRUE) |>
  left_join(target_data, by = "aid")

ctrl_vars = ctrl_var_names(control_data)

co2e_res = run_interaction_models(lm_data,    ctrl_vars, value = "co2e")
kr_res   = run_interaction_models(lm_data_kr, ctrl_vars, value = "kr")

lm_models       = co2e_res$models
lm_models_kr    = kr_res$models
lm_models_df    = co2e_res$df
lm_models_kr_df = kr_res$df

# Write HC3 regression tables as formatted stargazer text and CSV files.
.write_outputs = function(models, df, value, prefix = "interaction regressions") {
  txt_path = file.path(output, sprintf("%s %s.txt", prefix, value))
  csv_path = file.path(output, sprintf("%s %s.csv", prefix, value))
  ses      = lapply(models, function(m) sqrt(diag(vcovHC(m, type = "HC3"))))
  invisible(capture.output(stargazer(models, se = ses, out = txt_path)))
  write.csv(df, csv_path)
}
.write_outputs(lm_models,    lm_models_df,    "co2e")
.write_outputs(lm_models_kr, lm_models_kr_df, "kr")

# Export predicted differences between adopters and non-adopters at -1 SD,
# mean, and +1 SD environmental self-identity (kg CO2e or SEK per year).
write.csv(compute_esi_marginal_effects(co2e_res$models, lm_data,    "co2e"),
          file.path(output, "esi marginal effects co2e.csv"), row.names = FALSE)
write.csv(compute_esi_marginal_effects(kr_res$models,   lm_data_kr, "kr"),
          file.path(output, "esi marginal effects kr.csv"),   row.names = FALSE)

# Fit the primary additive models (without ESI x lifestyle interaction) on the
# same participant tables.
add_co2e_res = run_additive_models(lm_data,    ctrl_vars, value = "co2e")
add_kr_res   = run_additive_models(lm_data_kr, ctrl_vars, value = "kr")
.write_outputs(add_co2e_res$models, add_co2e_res$df, "co2e", prefix = "additive regressions")
.write_outputs(add_kr_res$models,   add_kr_res$df,   "kr",   prefix = "additive regressions")
