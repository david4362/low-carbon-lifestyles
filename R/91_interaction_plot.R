# Plot predicted total, direct, and indirect emissions across environmental
# self-identity for adopters and non-adopters. When fitted models or
# participant data are available, this script computes HC3 predictions, saves
# `interaction_plot_predictions.csv`, and writes `interaction_plot.png` to
# `output` (defaulting to `results/` when run standalone).

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr, warn.conflicts = FALSE)
  library(tidyr)
  library(stringr)
  library(patchwork)
})

local({
  if (!exists("LIFESTYLE_COLORS")) {
    const_path <- if (file.exists("R/00_constants.R")) "R/00_constants.R" else "00_constants.R"
    if (file.exists(const_path)) source(const_path, local = TRUE)
  }

  out_dir <- if (exists("output") && !is.null(output) && nzchar(output)) output else "results"
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  pred_csv_path <- file.path(out_dir, "interaction_plot_predictions.csv")

  has_models    <- exists("lm_models") && is.list(lm_models) && length(lm_models) == 9
  has_microdata <- exists("selected_emissions") && exists("target_data")

  # Load local mock data and build variables when run standalone without
  # participant tables in memory.
  if (!has_models && !has_microdata) {
    rdata_path <- if (file.exists("R/default_filter.RData")) "R/default_filter.RData" else "default_filter.RData"
    if (file.exists(rdata_path)) {
      load(rdata_path)
      utils_path <- if (file.exists("R/01_utils.R")) "R/01_utils.R" else "01_utils.R"
      if (file.exists(utils_path)) source(utils_path, local = TRUE)
      stat_vars_path <- if (file.exists("R/30_stat_vars.R")) "R/30_stat_vars.R" else "30_stat_vars.R"
      source(stat_vars_path, local = TRUE)
      has_microdata <- exists("selected_emissions") && exists("target_data")
    }
  }

  if (has_models || has_microdata) {
    suppressPackageStartupMessages({
      library(sandwich)
      library(lmtest)
    })
    if (!has_models) {
      if (!exists("fit_robust")) {
        utils_path <- if (file.exists("R/01_utils.R")) "R/01_utils.R" else "01_utils.R"
        if (file.exists(utils_path)) source(utils_path, local = TRUE)
      }
      person_df <- aggregate_person_co2e(selected_emissions) |>
        left_join(target_data, by = "aid")
      ctrl_vars_local <- ctrl_var_names(control_data)
      fitted_models   <- run_interaction_models(person_df, ctrl_vars_local, value = "co2e")$models
    } else {
      fitted_models <- lm_models
    }

    model_specs <- list(
      list(label = "Total emissions Car ownership",    lifestyle = "no_car",    label_ls = "Car-free",    label_out = "Total"),
      list(label = "Direct emissions Car ownership",   lifestyle = "no_car",    label_ls = "Car-free",    label_out = "Direct"),
      list(label = "Indirect emissions Car ownership", lifestyle = "no_car",    label_ls = "Car-free",    label_out = "Indirect"),
      list(label = "Total emissions Air travel",       lifestyle = "no_flying", label_ls = "Flight-free", label_out = "Total"),
      list(label = "Direct emissions Air travel",      lifestyle = "no_flying", label_ls = "Flight-free", label_out = "Direct"),
      list(label = "Indirect emissions Air travel",    lifestyle = "no_flying", label_ls = "Flight-free", label_out = "Indirect"),
      list(label = "Total emissions Diet",             lifestyle = "no_meat",   label_ls = "Meat-free",   label_out = "Total"),
      list(label = "Direct emissions Diet",            lifestyle = "no_meat",   label_ls = "Meat-free",   label_out = "Direct"),
      list(label = "Indirect emissions Diet",          lifestyle = "no_meat",   label_ls = "Meat-free",   label_out = "Indirect")
    )

    esi_range <- seq(-2, 2, length.out = 100)
    pred_all  <- list()

    for (spec in model_specs) {
      mod <- fitted_models[[spec$label]]
      V   <- sandwich::vcovHC(mod, type = "HC3")

      ls_var     <- paste0(spec$lifestyle, "TRUE")
      coef_names <- names(coef(mod))
      int_var    <- coef_names[grepl("esi", coef_names) & grepl(":", coef_names) & grepl(ls_var, coef_names)]
      if (length(int_var) != 1) stop("Could not find unique interaction term for ", spec$lifestyle)

      # Drop coefficients that are `NA` because of collinearity so that the
      # parameter vector matches the covariance matrix.
      beta_all <- coef(mod)
      keep     <- !is.na(beta_all)
      beta     <- beta_all[keep]

      # Hold all control variables at their sample means when computing
      # predictions.
      X_full <- model.matrix(mod)
      x_mean <- colMeans(X_full[, keep, drop = FALSE])

      for (group in c("Non-adopter", "Low-carbon lifestyle adopter")) {
        y_vec  <- numeric(length(esi_range))
        se_vec <- numeric(length(esi_range))

        for (i in seq_along(esi_range)) {
          x <- x_mean
          x["esi"] <- esi_range[i]
          if (group == "Non-adopter") {
            x[ls_var]  <- 0
            x[int_var] <- 0
          } else {
            x[ls_var]  <- 1
            x[int_var] <- esi_range[i]
          }
          y_vec[i]  <- sum(x * beta)
          se_vec[i] <- sqrt(as.numeric(t(x) %*% V %*% x))
        }

        pred_all[[length(pred_all) + 1L]] <- data.frame(
          lifestyle = spec$label_ls,
          outcome   = spec$label_out,
          group     = group,
          esi       = esi_range,
          pred_t    = y_vec / 1000,
          ci_lo_t   = (y_vec - 1.96 * se_vec) / 1000,
          ci_hi_t   = (y_vec + 1.96 * se_vec) / 1000,
          stringsAsFactors = FALSE
        )
      }
    }
    pred_df <- bind_rows(pred_all)
    write.csv(pred_df, pred_csv_path, row.names = FALSE)
    cat("Saved prediction data:", pred_csv_path, "\n")

  } else if (file.exists(pred_csv_path)) {
    cat("No microdata available; reading saved predictions from", pred_csv_path, "\n")
    pred_df <- read.csv(pred_csv_path, stringsAsFactors = FALSE)
  } else {
    stop("No microdata and no saved prediction CSV (", pred_csv_path, "). Run in TRE first.")
  }

  pred_df$lifestyle <- factor(pred_df$lifestyle, levels = c("Car-free", "Flight-free", "Meat-free"))
  pred_df$outcome   <- factor(pred_df$outcome,   levels = c("Total", "Direct", "Indirect"))
  pred_df$group     <- factor(pred_df$group,     levels = c("Low-carbon lifestyle adopter", "Non-adopter"))

  # Color each adopter curve by lifestyle and draw all non-adopter curves in grey.
  pred_df$fk <- factor(paste(pred_df$lifestyle, pred_df$group))
  fk_levels  <- levels(pred_df$fk)
  fk_cols    <- setNames(
    ifelse(grepl("Non-adopter", fk_levels), "#888888",
           LIFESTYLE_COLORS[sub(" Low-carbon lifestyle adopter", "", fk_levels)]),
    fk_levels
  )

  p <- ggplot(pred_df, aes(x = esi, y = pred_t, colour = fk, fill = fk)) +
    geom_ribbon(aes(ymin = ci_lo_t, ymax = ci_hi_t), alpha = 0.15, colour = NA) +
    geom_line(linewidth = 0.8) +
    facet_grid(outcome ~ lifestyle, scales = "free_y") +
    scale_colour_manual(values = fk_cols, guide = "none") +
    scale_fill_manual(values = fk_cols, guide = "none") +
    labs(
      x = "Environmental self-identity (standardised)",
      y = expression("Predicted CO"[2]*"e emissions (tCO"[2]*"e/year)")
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = 11),
      panel.border     = element_rect(colour = "grey70", fill = NA, linewidth = 0.5),
      panel.spacing    = unit(0.8, "lines")
    )

  legend_int <- ggplot() + xlim(0, 12) + ylim(0, 1) +
    annotate("segment", x = 2.0, xend = 2.6, y = 0.5, yend = 0.5,
             colour = "#888888", linewidth = 1.2) +
    annotate("text", x = 2.75, y = 0.5, label = "Non-adopter", hjust = 0,
             fontface = "italic", size = 3.8) +
    annotate("segment", x = 5.6, xend = 5.73, y = 0.5, yend = 0.5,
             colour = LIFESTYLE_COLORS[["Car-free"]], linewidth = 1.2) +
    annotate("segment", x = 5.73, xend = 5.86, y = 0.5, yend = 0.5,
             colour = LIFESTYLE_COLORS[["Flight-free"]], linewidth = 1.2) +
    annotate("segment", x = 5.86, xend = 5.99, y = 0.5, yend = 0.5,
             colour = LIFESTYLE_COLORS[["Meat-free"]], linewidth = 1.2) +
    annotate("text", x = 6.14, y = 0.5, label = "Adopter (lifestyle colour)", hjust = 0,
             fontface = "italic", size = 3.8) +
    theme_void() +
    theme(plot.margin = margin(2, 6, 0, 6),
          panel.border = element_rect(colour = "grey75", fill = NA, linewidth = 0.4))

  out_png <- file.path(out_dir, "interaction_plot.png")
  ggsave(out_png,
         plot = legend_int / p + plot_layout(heights = c(1, 18)),
         width = 10, height = 8.4, dpi = 300, bg = "white")
  cat("Saved:", out_png, "\n")
})
