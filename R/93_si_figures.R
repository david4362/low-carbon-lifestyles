# Create four supplementary coefficient plots from the exported CSV tables in
# `output` (defaulting to `results/` when run standalone). This script saves
# `si_forest_main.png`, `si_threshold_sensitivity.png`, `si_forest_diet.png`,
# and `si_forest_robustness.png`.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

if (!exists("output") || is.null(output) || !nzchar(output)) output <- "results"

lifestyle_labels <- if (exists("LIFESTYLE_DISPLAY_LABELS")) {
  LIFESTYLE_DISPLAY_LABELS
} else {
  c("no_car" = "Car-free", "no_flying" = "Flight-free", "no_meat" = "Meat-free")
}

theme_forest <- function() {
  theme_minimal(base_size = 10) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      strip.text         = element_text(face = "bold", size = 10),
      legend.position    = "top",
      legend.title       = element_blank(),
      plot.margin        = margin(10, 15, 10, 10)
    )
}

# Extract lifestyle coefficients from upstream CSV tables that use differing
# column names (`term`/`variable`, `std.error`/`stderr`, `p.value`/`p`),
# classify lifestyle and outcome labels, and compute 95% HC3 confidence
# intervals.
extract_lifestyle_terms <- function(df, term_col, outcome_col, se_col, p_col,
                                    include_interactions = FALSE,
                                    source_label = NULL) {
  term_vec    <- df[[term_col]]
  outcome_vec <- df[[outcome_col]]
  is_lifestyle_term <- grepl("^(no_car|no_flying|no_meat)TRUE$", term_vec) |
    (include_interactions & grepl("^esi:(no_car|no_flying|no_meat)TRUE$", term_vec))

  out <- df[is_lifestyle_term, , drop = FALSE]
  t_sub <- out[[term_col]]
  o_sub <- out[[outcome_col]]

  out$lifestyle <- case_when(
    grepl("no_car",    t_sub) ~ "no_car",
    grepl("no_flying", t_sub) ~ "no_flying",
    grepl("no_meat",   t_sub) ~ "no_meat",
    TRUE                      ~ NA_character_
  )
  out$coef_type <- ifelse(grepl("esi", t_sub), "ESI \u00d7 Lifestyle", "Lifestyle main effect")
  out$outcome_std <- case_when(
    grepl("^total",    o_sub, ignore.case = TRUE) ~ "Total",
    grepl("^direct",   o_sub, ignore.case = TRUE) ~ "Direct",
    grepl("^indirect", o_sub, ignore.case = TRUE) ~ "Indirect",
    TRUE                                          ~ NA_character_
  )
  out$std.error <- out[[se_col]]
  out$p.value   <- out[[p_col]]
  out$ci_low    <- out$estimate - 1.96 * out$std.error
  out$ci_high   <- out$estimate + 1.96 * out$std.error
  out$sig       <- ifelse(out$p.value < 0.05, "p < 0.05", "n.s.")
  if (!is.null(source_label)) out$source <- source_label
  out |> filter(!is.na(lifestyle), !is.na(outcome_std))
}

# 1. Main regression coefficients forest plot (metric tons of CO2e per year).
cat("[1/4] Key regression coefficients forest plot...\n")
reg_co2e <- read.csv(file.path(output, "interaction regressions co2e.csv"))

key_terms <- extract_lifestyle_terms(
  reg_co2e, term_col = "term", outcome_col = "model_name",
  se_col = "std.error", p_col = "p.value", include_interactions = TRUE
) |>
  mutate(
    est_t           = estimate / 1000,
    ci_low_t        = ci_low / 1000,
    ci_high_t       = ci_high / 1000,
    lifestyle_label = factor(lifestyle_labels[lifestyle], levels = c("Meat-free", "Flight-free", "Car-free")),
    outcome         = factor(outcome_std, levels = c("Total", "Direct", "Indirect")),
    coef_type       = factor(coef_type, levels = c("Lifestyle main effect", "ESI \u00d7 Lifestyle"))
  )

p1 <- ggplot(key_terms, aes(x = est_t, y = lifestyle_label, colour = sig, shape = coef_type)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey50", linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low_t, xmax = ci_high_t),
                  position = position_dodge(width = 0.5), size = 0.4, linewidth = 0.5) +
  facet_wrap(~ outcome, ncol = 3) +
  scale_colour_manual(values = c("p < 0.05" = "#1b7837", "n.s." = "grey55")) +
  scale_shape_manual(values = c("Lifestyle main effect" = 16, "ESI \u00d7 Lifestyle" = 17)) +
  labs(
    x = expression("Coefficient (tCO"[2]*"e/year)"),
    y = NULL,
    caption = "Points: estimate; whiskers: 95% CI (HC3 robust SEs). Green: p < 0.05."
  ) +
  theme_forest() +
  theme(plot.caption = element_text(size = 7, colour = "grey40", hjust = 0))

ggsave(file.path(output, "si_forest_main.png"), p1,
       width = 22, height = 8, units = "cm", dpi = 300, bg = "white")
cat("  Saved: si_forest_main.png\n")

# 2. Uncategorized-threshold sensitivity dot plot.
cat("[2/4] Threshold sensitivity dot plot...\n")
sens <- read.csv(file.path(output, "sensitivity_uncat_threshold.csv"))

sens_plot <- sens |>
  filter(threshold %in% c(0.05, 0.10, 0.15, 0.20)) |>
  extract_lifestyle_terms(
    term_col = "variable", outcome_col = "outcome",
    se_col = "stderr", p_col = "p"
  ) |>
  filter(outcome_std %in% c("Total", "Indirect")) |>
  mutate(
    lifestyle     = factor(lifestyle_labels[lifestyle], levels = c("Car-free", "Flight-free", "Meat-free")),
    outcome_label = factor(outcome_std, levels = c("Total", "Indirect")),
    threshold_pct = factor(paste0(threshold * 100, "%"), levels = c("5%", "10%", "15%", "20%"))
  )

p2 <- ggplot(sens_plot, aes(x = threshold_pct, y = estimate / 1000, colour = sig)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey50", linetype = "dashed") +
  geom_pointrange(aes(ymin = ci_low / 1000, ymax = ci_high / 1000),
                  size = 0.35, linewidth = 0.45) +
  facet_grid(outcome_label ~ lifestyle, scales = "free_y") +
  scale_colour_manual(values = c("p < 0.05" = "#1b7837", "n.s." = "grey55")) +
  labs(
    x = "Uncategorized-share threshold",
    y = expression("Coefficient (tCO"[2]*"e/year)"),
    caption = paste("Each threshold reselects participants and complete windows.",
                    "Whiskers: 95% CI (HC3 robust SEs).")
  ) +
  theme_forest() +
  theme(plot.caption = element_text(size = 7, colour = "grey40", hjust = 0))

ggsave(file.path(output, "si_threshold_sensitivity.png"), p2,
       width = 20, height = 14, units = "cm", dpi = 300, bg = "white")
cat("  Saved: si_threshold_sensitivity.png\n")

# 3. Diet-definition forest plot.
cat("[3/4] Diet-definition forest plot...\n")
diet                  <- read.csv(file.path(output, "robustness_diet_definitions.csv"))
diet_summary_for_plot <- read.csv(file.path(output, "robustness_diet_definitions_summary.csv"))
vegan_n_for_plot      <- diet_summary_for_plot$n_group[diet_summary_for_plot$definition == "vegan_only"]

diet_order <- c(
  baseline_non_meat   = "Meat-free",
  non_meat_excl_vegan = "Excl. vegan",
  vegan_only          = "Vegan only",
  vegetarian_only     = "Vegetarian only",
  vegfish_only        = "Vegfish only"
)

diet_plot <- diet |>
  filter(grepl("TRUE$", variable), !grepl("esi", variable)) |>
  mutate(
    outcome_label = case_when(
      outcome == "total"            ~ "Total",
      outcome == "direct_no_meat"   ~ "Direct",
      outcome == "indirect_no_meat" ~ "Indirect"
    ),
    ci_low    = estimate - 1.96 * stderr,
    ci_high   = estimate + 1.96 * stderr,
    sig       = ifelse(p < 0.05, "p < 0.05", "n.s."),
    def_label = paste0(diet_order[definition], " (n=", n_group, ")"),
    def_rank  = match(definition, names(diet_order))
  ) |>
  filter(!is.na(outcome_label))

ordered_defs <- diet_plot |>
  distinct(def_rank, def_label) |>
  arrange(desc(def_rank)) |>
  pull(def_label)

diet_plot <- diet_plot |>
  mutate(
    outcome_label = factor(outcome_label, levels = c("Total", "Direct", "Indirect")),
    def_label     = factor(def_label, levels = ordered_defs)
  )

p3 <- ggplot(diet_plot, aes(x = estimate / 1000, y = def_label, colour = sig)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey50", linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low / 1000, xmax = ci_high / 1000),
                  size = 0.4, linewidth = 0.5) +
  facet_wrap(~ outcome_label, ncol = 3, scales = "free_x") +
  scale_colour_manual(values = c("p < 0.05" = "#1b7837", "n.s." = "grey55")) +
  labs(
    x = expression("Coefficient (tCO"[2]*"e/year)"),
    y = NULL,
    caption = sprintf("Whiskers: 95%% CI (HC3 robust SEs). Vegan-only (n=%d): interpret with caution.",
                      vegan_n_for_plot)
  ) +
  theme_forest() +
  theme(plot.caption = element_text(size = 7, colour = "grey40", hjust = 0))

ggsave(file.path(output, "si_forest_diet.png"), p3,
       width = 22, height = 9, units = "cm", dpi = 300, bg = "white")
cat("  Saved: si_forest_diet.png\n")

# 4. Robustness comparison forest plot (Baseline vs IPW vs Green sample).
cat("[4/4] Robustness comparison forest plot...\n")
ipw   <- read.csv(file.path(output, "ipw_robustness.csv"))
green <- read.csv(file.path(output, "robustness_green_sample.csv"))

keep_cols <- c("lifestyle", "outcome_std", "estimate", "std.error", "p.value", "ci_low", "ci_high", "sig", "source")
robust_df <- bind_rows(
  extract_lifestyle_terms(reg_co2e, "term",     "model_name", "std.error", "p.value", source_label = "Baseline")[, keep_cols],
  extract_lifestyle_terms(ipw,      "variable", "model",      "stderr",    "p",       source_label = "IPW")[, keep_cols],
  extract_lifestyle_terms(green,    "variable", "outcome",    "stderr",    "p",       source_label = "Green sample")[, keep_cols]
) |>
  mutate(
    lifestyle_label = factor(lifestyle_labels[lifestyle], levels = c("Meat-free", "Flight-free", "Car-free")),
    outcome         = factor(outcome_std, levels = c("Total", "Direct", "Indirect")),
    source          = factor(source, levels = c("Baseline", "IPW", "Green sample"))
  )

p4 <- ggplot(robust_df, aes(x = estimate / 1000, y = lifestyle_label,
                              colour = source, shape = source)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey50", linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low / 1000, xmax = ci_high / 1000),
                  position = position_dodge(width = 0.5),
                  size = 0.35, linewidth = 0.45) +
  facet_wrap(~ outcome, ncol = 3, scales = "free_x") +
  scale_colour_manual(values = c("Baseline" = "#2c3e50", "IPW" = "#e67e22", "Green sample" = "#27ae60")) +
  scale_shape_manual(values = c("Baseline" = 16, "IPW" = 17, "Green sample" = 15)) +
  labs(
    x = expression("Lifestyle main effect (tCO"[2]*"e/year)"),
    y = NULL,
    caption = "Whiskers: 95% CI (HC3 robust SEs). Green sample is non-random (Section S1)."
  ) +
  theme_forest() +
  theme(plot.caption = element_text(size = 7, colour = "grey40", hjust = 0))

ggsave(file.path(output, "si_forest_robustness.png"), p4,
       width = 22, height = 8, units = "cm", dpi = 300, bg = "white")
cat("  Saved: si_forest_robustness.png\n")

cat("\nAll SI figures generated.\n")
