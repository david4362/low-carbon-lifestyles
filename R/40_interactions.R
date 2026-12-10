# Fit the main additive models and the interaction models for emissions and
# spending. This script writes regression tables, marginal effects, and
# interaction plots to `output`.
#
# Unit of observation:
#   - `lm_data`, `lm_data_kr`: one row per analytical participant (12-month sums)

suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(jtools); library(interactions)
  library(stargazer); library(broom); library(sandwich); library(lmtest)
})

# Aggregate emissions and spending per participant and join them to the
# control and lifestyle variables.
lm_data    <- aggregate_person_co2e(selected_emissions) |> left_join(target_data, by = "aid")
lm_data_kr <- aggregate_person_kr(selected_spending,  drop_non_cost = TRUE) |>
              left_join(target_data, by = "aid")

ctrl_vars <- ctrl_var_names(control_data)

# Plot predicted outcomes across environmental self-identity for adopters and
# non-adopters.
m       <- mean(lm_data$esi, na.rm = TRUE)
s       <- sd(  lm_data$esi, na.rm = TRUE)
min_esi <- min( lm_data$esi, na.rm = TRUE)
max_esi <- max( lm_data$esi, na.rm = TRUE)

inter_plot <- function(lifestyle, type, model, value) {
  args <- list(model = model, pred = quote(esi), modx = as.name(lifestyle),
               xvals = c(m - s, m, m + s),
               x.label = "ESI score (-1 SD, m, +1 SD)",
               y.label = if (value == "co2e") "CO2e emissions" else "Kr spent",
               legend.main = plot_labels[[lifestyle]],
               main.title  = plot_labels[[type]],
               x.lim = c(min_esi, max_esi))
  p <- tryCatch(do.call(interact_plot, c(args, list(robust = "HC3", interval = TRUE))),
                error = function(e) {
                  message(sprintf("interact_plot fallback for %s/%s: %s",
                                  lifestyle, type, conditionMessage(e)))
                  do.call(interact_plot, c(args, list(interval = FALSE)))
                })
  p + theme_apa() +
    scale_x_continuous(limits = c(min_esi, max_esi)) +
    theme(legend.position = "bottom",
          plot.title  = element_text(face = "bold", size = 18),
          axis.title  = element_text(size = 18),
          axis.text   = element_text(size = 16),
          legend.text = element_text(size = 16),
          legend.title= element_text(size = 16)) +
    scale_color_brewer(palette = "Dark2") +
    scale_linetype_manual(values = c("solid","dashed","dotted"))
}

# Fit all nine interaction models for one outcome unit and save each
# interaction plot.
.run_and_plot <- function(person_df, value) {
  res <- run_interaction_models(person_df, ctrl_vars, value = value)
  for (i in seq_along(res$models)) {
    label    <- names(res$models)[i]
    parts    <- strsplit(label, " ")[[1]]
    type_lc  <- tolower(parts[[1]])
    lifestyle <- LIFESTYLES[ceiling(i / 3)]
    p <- inter_plot(lifestyle, type_lc, res$models[[i]], value)
    fn <- file.path(output, sprintf("%s %s %s.png", type_lc, lifestyle, value))
    ggsave(fn, p, create.dir = TRUE)
  }
  res
}

co2e_res <- .run_and_plot(lm_data,    "co2e")
kr_res   <- .run_and_plot(lm_data_kr, "kr")

lm_models     <- co2e_res$models
lm_models_kr  <- kr_res$models
lm_models_df  <- co2e_res$df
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
