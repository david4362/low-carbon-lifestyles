# Compute residual distributions for indirect emissions and summarize sample
# characteristics across thirds of environmental self-identity. This script
# writes the residual plot and two summary tables in HTML format to `output`.

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2)
  library(tidysdm); library(gt); library(boot); library(patchwork)
})

ctrl_vars <- ctrl_var_names(control_data)

esi_values <- target_data$esi[is.finite(target_data$esi)]
if (length(esi_values) < 3)
  stop("SI diagnostics require at least 3 finite ESI values.")

# Compute the shares of positive and negative residuals from each regression
# for one bootstrap sample.
.res_share_stat <- function(formula, data, indices) {
  res <- residuals(lm(formula, data = data[indices, ]))
  c(mean(res >= 0), mean(res < 0))
}

.norm_ci <- function(reps, index, prefix) {
  ci <- boot.ci(reps, type = "norm", index = index)$normal
  if (is.null(ci) || any(!is.finite(ci))) stop("Residual bootstrap confidence interval is unavailable.")
  names(ci) <- paste0(prefix, ".V", seq_along(ci))
  ci
}

esi_tetriles <- quantile(esi_values, c(0, 1/3, 2/3, 1), na.rm = TRUE)
# Keep the full sample here so that the residual plot matches the
# Kolmogorov-Smirnov tests in `master_analysis.R`. Participants with missing
# environmental self-identity receive `NA` for `esi_tetrile` and are excluded
# from the residual tables.
lm_data_si <- lm_data |>
  mutate(
  esi_tetrile = case_when(
    !is.finite(esi)       ~ NA_character_,
    esi < esi_tetriles[2] ~ "Low",
    esi > esi_tetriles[3] ~ "High",
    TRUE                  ~ "Middle"
  )
)

lm_cov_residuals <- bind_rows(lapply(LIFESTYLES, function(ls) {
  indirect <- paste0("indirect_", ls)
  f <- as.formula(sprintf("%s ~ %s", indirect, paste(ctrl_vars, collapse = "+")))
  reps <- boot(lm_data_si, statistic = .res_share_stat, R = 500, formula = f)
  ci_pos <- .norm_ci(reps, index = 1, prefix = "ci_pos")
  ci_neg <- .norm_ci(reps, index = 2, prefix = "ci_neg")
  res    <- residuals(lm(f, data = lm_data_si, na.action = na.exclude))
  cbind(res = res / 1000,
        lm_data_si |> select(all_of(ls), esi_tetrile) |> rename(lifestyle = 1),
        mname = indirect, ci_pos = ci_pos, ci_neg = ci_neg)
}))

plot_data <- lm_cov_residuals |>
  mutate(
    mname     = dplyr::case_match(mname,
                                  "indirect_no_car"    ~ "Car-free",
                                  "indirect_no_flying" ~ "Flight-free",
                                  "indirect_no_meat"   ~ "Meat-free"),
    mname     = factor(mname, levels = c("Meat-free", "Flight-free", "Car-free")),
    lifestyle = relevel(factor(if_else(lifestyle, "Adopter", "Non-adopter")),
                        ref = "Non-adopter")
  )

.life_col <- if (exists("LIFESTYLE_COLORS")) {
  LIFESTYLE_COLORS
} else {
  c("Car-free" = "#4477AA", "Flight-free" = "#EE6677", "Meat-free" = "#228833")
}

# Map each adopter half of a split violin to its lifestyle color and each
# non-adopter half to grey.
.fk_levels <- c("Car-free Non-adopter", "Car-free Adopter",
                 "Flight-free Non-adopter", "Flight-free Adopter",
                 "Meat-free Non-adopter", "Meat-free Adopter")
.fk_cols   <- c("Car-free Non-adopter"    = "#cccccc", "Car-free Adopter"    = .life_col[["Car-free"]],
                "Flight-free Non-adopter" = "#cccccc", "Flight-free Adopter" = .life_col[["Flight-free"]],
                "Meat-free Non-adopter"   = "#cccccc", "Meat-free Adopter"   = .life_col[["Meat-free"]])

plot_data <- plot_data |>
  mutate(fk = factor(paste(mname, lifestyle), levels = .fk_levels))

# Restrict the summary tables of residuals to the high and low thirds of
# environmental self-identity while keeping the full sample for the figure.
plot_data_esi <- plot_data |> filter(esi_tetrile %in% c("High", "Low"))

.violin_base <- function(data) {
  ado <- filter(data, lifestyle == "Adopter")
  nad <- filter(data, lifestyle == "Non-adopter")
  q <- quantile(data$res, c(0.05, 0.95), na.rm = TRUE)
  lim <- max(abs(q))
  ado_cols <- .life_col[as.character(unique(ado$mname))]
  ggplot(data, aes(x = mname, y = res, fill = fk)) +
    geom_split_violin(alpha = 0.7) +
    geom_boxplot(data = ado, aes(x = mname, y = res, fill = mname), inherit.aes = FALSE,
                 width = 0.15, position = position_nudge(x = 0.13),
                 outliers = FALSE, coef = 0, staplewidth = 0,
                 colour = "grey20", linewidth = 0.4) +
    geom_boxplot(data = nad, aes(x = mname, y = res), inherit.aes = FALSE,
                 width = 0.15, position = position_nudge(x = -0.13),
                 outliers = FALSE, coef = 0, staplewidth = 0,
                 fill = "#cccccc", colour = "grey20", linewidth = 0.4) +
    labs(x = NULL,
         y = expression("Deviation from predicted indirect emissions (tCO"[2]*"e per person/year)"),
         fill = NULL) +
    scale_fill_manual(values = c(.fk_cols, .life_col), guide = "none") +
        coord_flip(ylim = c(-lim, lim)) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none",
          panel.grid.major.y = element_blank())
}

# Draw a custom legend with lifestyle colors for adopters and grey for
# non-adopters.
legend_v2 <- ggplot() + xlim(0, 12) + ylim(0, 1) +
  annotate("rect", xmin = 2.0, xmax = 2.27, ymin = 0.30, ymax = 0.70, fill = "#4477AA") +
  annotate("rect", xmin = 2.27, xmax = 2.54, ymin = 0.30, ymax = 0.70, fill = "#EE6677") +
  annotate("rect", xmin = 2.54, xmax = 2.81, ymin = 0.30, ymax = 0.70, fill = "#228833") +
  annotate("text", x = 2.96, y = 0.5, label = "Adopter", hjust = 0,
           fontface = "italic", size = 3.8) +
  annotate("rect", xmin = 6.0, xmax = 6.6, ymin = 0.30, ymax = 0.70, fill = "#cccccc") +
  annotate("text", x = 6.75, y = 0.5, label = "Non-adopter", hjust = 0,
           fontface = "italic", size = 3.8) +
  annotate("rect", xmin = 1.7, xmax = 9.1, ymin = 0.18, ymax = 0.82,
           color = "grey75", fill = NA, linewidth = 0.4) +
  theme_void() +
  theme(plot.margin = margin(4, 6, 2, 6))

ggsave(file.path(output, "Residuals distribution.png"),
       legend_v2 / .violin_base(plot_data) + plot_layout(heights = c(1, 13)),
       units = "cm", width = 15, height = 12, bg = "white")


.residual_table <- plot_data_esi |>
  group_by(mname, lifestyle, esi_tetrile) |>
  summarise(
    mean_res   = mean(res, na.rm = TRUE),
    median_res = median(res, na.rm = TRUE),
    share_pos  = mean(res >= 0, na.rm = TRUE),
    ci_pos     = sprintf("(%.2f%%, %.2f%%)", median(ci_pos.V2), median(ci_pos.V3)),
    share_neg  = mean(res < 0, na.rm = TRUE),
    ci_neg     = sprintf("(%.2f%%, %.2f%%)", median(ci_neg.V2), median(ci_neg.V3)),
    .groups    = "drop"
  ) |>
  gt() |> tab_header(title = "Regression residuals") |>
  cols_label(lifestyle = "Lifestyle", mean_res = "Mean", median_res = "Median",
             share_pos = "% >= 0", ci_pos = "95% CI",
             share_neg = "% < 0",  ci_neg = "95% CI", esi_tetrile = "ESI") |>
  fmt_percent(columns = c(share_pos, share_neg), decimals = 1) |>
  fmt_number(columns = c(mean_res, median_res), decimals = 0)

gtsave(.residual_table, file.path(output, "Residuals table ESI.html"))

# Build the descriptive summary table for each third of environmental
# self-identity and for the full sample.
.pct <- function(tab) paste0(round(tab * 100, 0), "%", collapse = ", ")

.summary_row <- function(d) d |> summarise(
  n           = n(),
  income      = round(mean(income_centered)),
  gender      = list(table(sex)/n()),
  age         = list(table(age_group)/n()),
  children    = list(table(no_children)/n()),
  pop_density = round(mean(pop_density_log_centered), 2),
  city        = list(table(major_city)/n()),
  edu         = list(table(education)/n()),
  house       = list(table(separate_house)/n()),
  no_car      = mean(no_car == TRUE),
  no_meat     = mean(no_meat == TRUE),
  no_flying   = mean(no_flying == TRUE),
  .groups     = "drop"
) |> mutate(across(c(gender, age, children, city, edu, house), ~ vapply(.x, .pct, character(1))))

per_tetrile <- lm_data_si |> group_by(esi_tetrile) |> .summary_row()
all_users   <- lm_data_si |> .summary_row() |> mutate(esi_tetrile = "All")

user_table <- bind_rows(per_tetrile, all_users) |>
  gt(rowname_col = "esi_tetrile") |> tab_stubhead(label = "ESI") |>
  fmt_percent(columns = c("no_car","no_meat","no_flying"), decimals = 0) |>
  cols_label(income = "Centered income", gender = "Male/Female",
             age = "Age group", children = "Have/no children",
             pop_density = "Centered log population density",
             city = "In major city", edu = "Education level",
             house = "Apartment/House",
             no_car = "Car-free", no_meat = "Meat-free", no_flying = "Flight-free") |>
  tab_footnote("18-29, 30-44, 45-65, 65+",
               locations = cells_column_labels(columns = age)) |>
  tab_footnote("Grundskola, Gymnasium, Eftergymnasial <2 år, Eftergymnasial >=2 år, Forskare",
               locations = cells_column_labels(columns = edu)) |>
  cols_align(align = "center")

gtsave(user_table, file.path(output, "ESI tetrile groups.html"))
