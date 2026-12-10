# Fit the main additive models and the interaction models for emissions and
# spending. This script writes formatted text tables, CSV coefficient tables,
# and environmental self-identity marginal effects to `output`.
#
# Unit of observation:
#   - `lm_data`, `lm_data_kr`: one row per analytical participant (12-month sums)

suppressPackageStartupMessages({
  library(dplyr)
  library(stargazer)
  library(broom)
  library(sandwich)
  library(lmtest)
})

# Aggregate emissions and spending per participant and join them to the
# control and lifestyle variables.
lm_data    <- aggregate_person_co2e(selected_emissions) |> left_join(target_data, by = "aid")
lm_data_kr <- aggregate_person_kr(selected_spending,  drop_non_cost = TRUE) |>
              left_join(target_data, by = "aid")

ctrl_vars <- ctrl_var_names(control_data)

co2e_res <- run_interaction_models(lm_data,    ctrl_vars, value = "co2e")
kr_res   <- run_interaction_models(lm_data_kr, ctrl_vars, value = "kr")

lm_models       <- co2e_res$models
lm_models_kr    <- kr_res$models
lm_models_df    <- co2e_res$df
lm_models_kr_df <- kr_res$df

# Write regression tables with HC3 standard errors as formatted text and CSV
# files, and write plain summaries of each model if `stargazer` fails.
.write_outputs <- function(models, df, value, prefix = "interaction regressions") {
  txt_path <- file.path(output, sprintf("%s %s.txt", prefix, value))
  csv_path <- file.path(output, sprintf("%s %s.csv", prefix, value))
  ses <- lapply(models, function(m) sqrt(diag(vcovHC(m, type = "HC3"))))
  tryCatch(
    stargazer(models, se = ses, out = txt_path),
    error = function(e) {
      message(sprintf("stargazer text export fallback for %s: %s",
                      value, conditionMessage(e)))
    }
  )
  if (!file.exists(txt_path) || isTRUE(file.info(txt_path)$size == 0)) {
    fallback_txt <- unlist(lapply(seq_along(models), function(i) {
      c(sprintf("==== %s ====", names(models)[i]),
        capture.output(print(summary(models[[i]]))),
        "")
    }))
    writeLines(fallback_txt, txt_path)
  }
  write.csv(df, csv_path)
}
.write_outputs(lm_models,    lm_models_df,    "co2e")
.write_outputs(lm_models_kr, lm_models_kr_df, "kr")

# Export predicted differences between adopters and non-adopters at low,
# mean, and high environmental self-identity. Values are reported in kg CO2e
# or SEK per year.
write.csv(compute_esi_marginal_effects(co2e_res$models, lm_data,    "co2e"),
          file.path(output, "esi marginal effects co2e.csv"), row.names = FALSE)
write.csv(compute_esi_marginal_effects(kr_res$models,   lm_data_kr, "kr"),
          file.path(output, "esi marginal effects kr.csv"),   row.names = FALSE)

# Fit the primary additive models without an interaction between lifestyle
# and environmental self-identity. These models use the same participant
# tables as the interaction models and write CSV and text tables to `output`.
add_co2e_res <- run_additive_models(lm_data,    ctrl_vars, value = "co2e")
add_kr_res   <- run_additive_models(lm_data_kr, ctrl_vars, value = "kr")
.write_outputs(add_co2e_res$models, add_co2e_res$df, "co2e", prefix = "additive regressions")
.write_outputs(add_kr_res$models,   add_kr_res$df,   "kr",   prefix = "additive regressions")
