# Compute direct and indirect waterfall components, HC3 linear-combination
# standard errors at +/- 1 SD environmental self-identity, proportional
# re-spending benchmark coordinates, and plotting coordinates. Writes
# `waterfall_stage_components.csv`, `waterfall_rebound_values.csv`, and
# `waterfall_plot_values.csv` to `output`, and leaves `stage_components`,
# `rebound`, and `plot_data` in memory for `60_waterfall.R`.
#
# Unit of observation:
#   - `stage_components`: one row per lifestyle x stage (direct, indirect)
#   - `rebound`: one row per lifestyle (average scenario)
#   - `plot_data`: one row per lifestyle x scenario (average, high_esi, low_esi)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(sandwich)
})

# Load the regression tables from the additive and interaction models that
# `40_interactions.R` exported.
lm_models_df        <- read.csv(file.path(output, "interaction regressions co2e.csv")) |> select(-X)
lm_additive_co2e_df <- read.csv(file.path(output, "additive regressions co2e.csv"))
lm_additive_kr_df   <- read.csv(file.path(output, "additive regressions kr.csv"))

# Compute the benchmark for proportional re-spending from direct spending
# differences and non-focal carbon intensity using the shared helpers in
# `01_utils.R`.
unspent <- lm_additive_kr_df |>
  filter(grepl("Direct", model_name),
         grepl("no_car|no_flying|no_meat", term),
         !grepl("esi", term)) |>
  select(estimate, term)

.intensity_tbl <- if (exists("intensity_data")) {
  intensity_data
} else {
  compute_indirect_intensity_data(selected_emissions, selected_spending, target_data)
}

rebound <- tibble(
  term      = paste0(LIFESTYLES, "TRUE"),
  non_focal = vapply(LIFESTYLES, compute_non_focal_intensity, numeric(1),
                     intensity_data = .intensity_tbl, adopter = FALSE),
  focal     = vapply(LIFESTYLES, compute_non_focal_intensity, numeric(1),
                     intensity_data = .intensity_tbl, adopter = TRUE)
) |>
  left_join(unspent, by = "term") |>
  mutate(
    direct_spending_change_kr = estimate,
    rebound_focal     = focal     * estimate / -1000,
    rebound_non_focal = non_focal * estimate / -1000,
    rebound_mean      = rowMeans(cbind(rebound_focal, rebound_non_focal), na.rm = TRUE),
    rebound_mean      = if_else(is.nan(rebound_mean), NA_real_, rebound_mean),
    scenario          = "average",
    category          = unname(LIFESTYLE_DISPLAY_LABELS[sub("TRUE$", "", term)])
  ) |>
  select(category, scenario, direct_spending_change_kr, focal, non_focal,
         rebound_focal, rebound_non_focal, rebound_mean)

# Extract direct and indirect estimates from the interaction models for each
# lifestyle.
stage_components <- lm_models_df |>
  filter(grepl("Direct|Indirect", model_name),
         grepl("no_car|no_flying|no_meat", term)) |>
  mutate(
    category = case_when(
      str_detect(term, "car")    ~ "Car-free",
      str_detect(term, "flying") ~ "Flight-free",
      str_detect(term, "meat")   ~ "Meat-free"
    ),
    stage          = if_else(str_detect(model_name, "Indirect"), "indirect", "direct"),
    is_interaction = str_detect(term, "esi:"),
    std_error      = if ("std.error" %in% names(lm_models_df)) std.error else NA_real_
  ) |>
  group_by(category, stage) |>
  summarise(
    base_val   = sum(estimate[!is_interaction]),
    inter_val  = sum(estimate[is_interaction]),
    base_se    = sqrt(sum((std_error[!is_interaction])^2, na.rm = TRUE)),
    inter_se   = sqrt(sum((std_error[is_interaction])^2, na.rm = TRUE)),
    average    = -base_val / 1000,
    average_se = base_se / 1000,
    .groups    = "drop"
  )

# Use additive estimates for the average scenario. Use interaction estimates
# for the low and high environmental self-identity scenarios.
stage_components$additive_val <- NA_real_
stage_components$additive_se <- NA_real_
for (i in seq_len(nrow(stage_components))) {
  term <- switch(as.character(stage_components$category[i]),
                 "Car-free" = "no_carTRUE",
                 "Flight-free" = "no_flyingTRUE",
                 "Meat-free" = "no_meatTRUE")
  prefix <- if (stage_components$stage[i] == "direct") "Direct emissions " else "Indirect emissions "
  row <- lm_additive_co2e_df$term == term & startsWith(lm_additive_co2e_df$model_name, prefix)
  stage_components$additive_val[i] <- lm_additive_co2e_df$estimate[row]
  stage_components$additive_se[i] <- lm_additive_co2e_df$std.error[row]
}
stage_components$average <- -stage_components$additive_val / 1000
stage_components$average_se <- stage_components$additive_se / 1000

esi_main_effects <- lm_models_df |>
  filter(grepl("Direct|Indirect", model_name), term == "esi") |>
  mutate(
    category = case_when(
      str_detect(model_name, regex("car",       ignore_case = TRUE)) ~ "Car-free",
      str_detect(model_name, regex("air|fly",   ignore_case = TRUE)) ~ "Flight-free",
      str_detect(model_name, regex("meat|diet", ignore_case = TRUE)) ~ "Meat-free"
    ),
    stage  = if_else(str_detect(model_name, "Indirect"), "indirect", "direct"),
    esi_se = if ("std.error" %in% names(lm_models_df)) std.error else NA_real_
  ) |>
  select(category, stage, esi_main = estimate, esi_se)

# Compute the HC3 standard error for the combined lifestyle and identity
# effect at one standard deviation above or below mean identity.
.lincomb_se <- function(category, stage, esi_val) {
  model_label <- paste(if (stage == "direct") "Direct" else "Indirect",
                       "emissions",
                       switch(category,
                              "Car-free" = "Car ownership",
                              "Flight-free" = "Air travel",
                              "Meat-free" = "Diet"))
  ls_term <- switch(category,
                    "Car-free" = "no_carTRUE",
                    "Flight-free" = "no_flyingTRUE",
                    "Meat-free" = "no_meatTRUE")
  m  <- lm_models[[model_label]]
  V  <- vcovHC(m, type = "HC3")
  ix <- paste0("esi:", ls_term)
  if (!ix %in% rownames(V)) ix <- paste0(ls_term, ":esi")
  terms    <- c(ls_term, "esi", ix)
  contrast <- c(1, esi_val, esi_val)
  sqrt(as.numeric(t(contrast) %*% V[terms, terms] %*% contrast)) / 1000
}

stage_components <- stage_components |>
  left_join(esi_main_effects, by = c("category", "stage")) |>
  mutate(
    high_esi = -(base_val + inter_val + esi_main) / 1000,
    low_esi  = -(base_val - inter_val - esi_main) / 1000
  ) |>
  rowwise() |>
  mutate(high_esi_se = .lincomb_se(category, stage,  1),
         low_esi_se  = .lincomb_se(category, stage, -1)) |>
  ungroup()

# Reshape the stage estimates, confidence intervals, and benchmark values
# into plotting coordinates.
plot_data <- stage_components |>
  pivot_longer(c(high_esi, average, low_esi),
               names_to = "scenario", values_to = "value") |>
  select(category, stage, scenario, value) |>
  pivot_wider(names_from = stage, values_from = value) |>
  left_join(
    stage_components |>
      pivot_longer(c(high_esi_se, average_se, low_esi_se),
                   names_to = "scenario_se", values_to = "value_se") |>
      mutate(scenario = str_replace(scenario_se, "_se$", "")) |>
      select(category, stage, scenario, value_se) |>
      pivot_wider(names_from = stage, values_from = value_se, names_prefix = "se_"),
    by = c("category", "scenario")
  ) |>
  left_join(
    stage_components |>
      select(category, stage, base_val, inter_val, additive_val) |>
      pivot_wider(names_from = stage, values_from = c(base_val, inter_val, additive_val), names_sep = "_"),
    by = "category"
  ) |>
  mutate(
    baseline = 0, x_mid = baseline + direct, x_end = x_mid + indirect,
    category = factor(category, levels = c("Car-free", "Flight-free", "Meat-free")),
    label = dplyr::case_match(scenario,
                              "average"  ~ "Average",
                              "high_esi" ~ "High ESI",
                              "low_esi"  ~ "Low ESI"),
    y_solid  = dplyr::case_match(scenario,
                                 "average"  ~ 1.5,
                                 "high_esi" ~ 1.0,
                                 "low_esi"  ~ 0.7),
    y_dotted = dplyr::case_match(scenario,
                                 "average"  ~ 1.6,
                                 "high_esi" ~ 1.1,
                                 "low_esi"  ~ 0.8),
    arrow_start    = x_end - sign(x_end - x_mid) * 0.01,
    direct_ci_low  = x_mid - 1.96 * se_direct,   direct_ci_high = x_mid + 1.96 * se_direct,
    total_ci_low   = x_end - 1.96 * se_indirect, total_ci_high  = x_end + 1.96 * se_indirect
  ) |>
  left_join(rebound, by = c("scenario", "category")) |>
  mutate(rebound_plot_x = x_mid - rebound_non_focal)

# Order lifestyles by the absolute size of their average total effect.
.cat_order <- plot_data |>
  filter(scenario == "average") |>
  group_by(category) |>
  summarise(m = abs(mean(x_end, na.rm = TRUE)), .groups = "drop") |>
  arrange(desc(m)) |>
  pull(category) |>
  as.character()

plot_data <- plot_data |>
  mutate(
    category = factor(as.character(category), levels = .cat_order),
    indirect_sign = case_when(indirect > 0 ~ "positive",
                              indirect < 0 ~ "negative",
                              TRUE ~ "neutral"),
    y_solid_adjusted = dplyr::case_match(scenario,
                                         "average"  ~ 1.5,
                                         "high_esi" ~ 1.0,
                                         "low_esi"  ~ 0.65),
    color_group = paste(as.character(category), label)
  )

write.csv(stage_components, file.path(output, "waterfall_stage_components.csv"), row.names = FALSE)
write.csv(rebound |> rename(`Redirected spending` = rebound_non_focal),
          file.path(output, "waterfall_rebound_values.csv"), row.names = FALSE)
write.csv(
  plot_data |>
    mutate(category = as.character(category)) |>
    select(category, scenario, label,
           direct, indirect, additive_val_direct, additive_val_indirect,
           base_val_direct, inter_val_direct, base_val_indirect, inter_val_indirect,
           baseline, x_mid, x_end, arrow_start,
           direct_ci_low, direct_ci_high, total_ci_low, total_ci_high,
           y_solid, y_dotted, direct_spending_change_kr, focal, non_focal,
           rebound_focal, rebound_non_focal, rebound_mean, rebound_plot_x),
  file.path(output, "waterfall_plot_values.csv"), row.names = FALSE
)
cat("  Saved: waterfall_stage_components.csv, waterfall_rebound_values.csv, waterfall_plot_values.csv\n")
