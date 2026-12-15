# Plot predicted total, direct, and indirect emissions across environmental
# self-identity for adopters and non-adopters from the fitted interaction
# models (`lm_models` from `40_interactions.R`) with HC3 95% confidence bands.
# Writes `interaction_plot_predictions.csv` and `interaction_plot.png` to `output`.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr, warn.conflicts = FALSE)
  library(patchwork)
  library(sandwich)
})

local({
  model_specs = list(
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

  esi_range = seq(-2, 2, length.out = 100)
  pred_all  = list()

  for (spec in model_specs) {
    mod      = lm_models[[spec$label]]
    V        = sandwich::vcovHC(mod, type = "HC3")
    ls_var   = paste0(spec$lifestyle, "TRUE")
    int_var  = paste0("esi:", ls_var)

    # Drop any collinear NA coefficients so the parameter vector aligns with V.
    beta_all = coef(mod)
    keep     = !is.na(beta_all)
    beta     = beta_all[keep]
    x_mean   = colMeans(model.matrix(mod)[, keep, drop = FALSE])

    for (group in c("Non-adopter", "Low-carbon lifestyle adopter")) {
      y_vec  = numeric(length(esi_range))
      se_vec = numeric(length(esi_range))

      for (i in seq_along(esi_range)) {
        x = x_mean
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

  pred_df       = bind_rows(pred_all)
  pred_csv_path = file.path(output, "interaction_plot_predictions.csv")
  write.csv(pred_df, pred_csv_path, row.names = FALSE)
  cat("Saved prediction data:", pred_csv_path, "\n")

  pred_df$lifestyle <- factor(pred_df$lifestyle, levels = c("Car-free", "Flight-free", "Meat-free"))
  pred_df$outcome   <- factor(pred_df$outcome,   levels = c("Total", "Direct", "Indirect"))
  pred_df$group     <- factor(pred_df$group,     levels = c("Low-carbon lifestyle adopter", "Non-adopter"))

  # Color adopter curves by lifestyle and draw all non-adopter curves in grey.
  pred_df$fk <- factor(paste(pred_df$lifestyle, pred_df$group))
  fk_levels  = levels(pred_df$fk)
  fk_cols    = setNames(
    ifelse(grepl("Non-adopter", fk_levels), "#888888",
           LIFESTYLE_COLORS[sub(" Low-carbon lifestyle adopter", "", fk_levels)]),
    fk_levels
  )

  p = ggplot(pred_df, aes(x = esi, y = pred_t, colour = fk, fill = fk)) +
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

  legend_int = ggplot() + xlim(0, 12) + ylim(0, 1) +
    annotate("segment", x = 2.0,  xend = 2.6,  y = 0.5, yend = 0.5, colour = "#888888", linewidth = 1.2) +
    annotate("text",    x = 2.75, y = 0.5, label = "Non-adopter", hjust = 0, fontface = "italic", size = 3.8) +
    annotate("segment", x = 5.6,  xend = 5.73, y = 0.5, yend = 0.5, colour = LIFESTYLE_COLORS[["Car-free"]],    linewidth = 1.2) +
    annotate("segment", x = 5.73, xend = 5.86, y = 0.5, yend = 0.5, colour = LIFESTYLE_COLORS[["Flight-free"]], linewidth = 1.2) +
    annotate("segment", x = 5.86, xend = 5.99, y = 0.5, yend = 0.5, colour = LIFESTYLE_COLORS[["Meat-free"]],   linewidth = 1.2) +
    annotate("text",    x = 6.14, y = 0.5, label = "Adopter (lifestyle colour)", hjust = 0, fontface = "italic", size = 3.8) +
    theme_void() +
    theme(plot.margin  = margin(2, 6, 0, 6),
          panel.border = element_rect(colour = "grey75", fill = NA, linewidth = 0.4))

  out_png = file.path(output, "interaction_plot.png")
  ggsave(out_png,
         plot = legend_int / p + plot_layout(heights = c(1, 18)),
         width = 10, height = 8.4, dpi = 300, bg = "white")
  cat("Saved:", out_png, "\n")
})
