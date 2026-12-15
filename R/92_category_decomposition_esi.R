# Plot differences in indirect emissions by broad category at high and low
# environmental self-identity as a grouped bar chart. Reads
# `category regression co2e.csv` from `output` and writes
# `category_decomposition_esi.png` to `output`.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(patchwork)
})

local({
  cat_df = read.csv(file.path(output, "category regression co2e.csv")) |> select(-X)

  broad_cats = c(
    "Other_products_co2e", "Food_co2e", "Aviation_LDT_co2e",
    "Other_services_co2e", "Car_Public_co2e", "Housing_co2e",
    "Other_misc_co2e", "Vacation_LDT_co2e"
  )

  cat_labels = c(
    "Other_products_co2e" = "Other products",
    "Food_co2e"           = "Food",
    "Aviation_LDT_co2e"   = "Air travel",
    "Other_services_co2e" = "Other services",
    "Car_Public_co2e"     = "Car & public transport",
    "Housing_co2e"        = "Housing",
    "Other_misc_co2e"     = "Remaining categories",
    "Vacation_LDT_co2e"   = "Vacation travel"
  )

  # Extract +/- 1 SD ESI estimates and the ESI main effect per broad category
  # so both high- and low-ESI adopters are referenced to a common non-adopter
  # at zero ESI.
  interaction_data = cat_df |>
    filter(part %in% broad_cats, lifestyle_variable %in% LIFESTYLES, grepl(":esi$", variable)) |>
    select(lifestyle = lifestyle_variable, category = part, est_low, est_high)

  esi_main = cat_df |>
    filter(part %in% broad_cats, lifestyle_variable %in% LIFESTYLES, variable == "esi") |>
    select(lifestyle = lifestyle_variable, category = part, beta_esi = estimate)

  # Shift to the common ESI = 0 non-adopter reference and convert monthly kg to
  # annual metric tons.
  plot_data = interaction_data |>
    left_join(esi_main, by = c("lifestyle", "category")) |>
    mutate(est_high = est_high + beta_esi, est_low = est_low - beta_esi) |>
    pivot_longer(cols = c(est_low, est_high), names_to = "esi_level", values_to = "estimate_kg") |>
    mutate(
      estimate_t      = estimate_kg * 12 / 1000,
      esi_level       = factor(
        ifelse(esi_level == "est_high", "High ESI (+1 SD)", "Low ESI (\u22121 SD)"),
        levels = c("High ESI (+1 SD)", "Low ESI (\u22121 SD)")
      ),
      category_label  = cat_labels[category],
      lifestyle_label = LIFESTYLE_DISPLAY_LABELS[lifestyle]
    )

  # Omit each lifestyle's own direct category because this figure displays only
  # indirect effects.
  focal_label_map = c(
    "Car-free"    = "Car & public transport",
    "Flight-free" = "Air travel",
    "Meat-free"   = "Food"
  )
  plot_data = plot_data |>
    filter(!(lifestyle == "no_car"    & category == "Car_Public_co2e") &
           !(lifestyle == "no_flying" & category == "Aviation_LDT_co2e") &
           !(lifestyle == "no_meat"   & category == "Food_co2e"))

  # Order categories bottom-to-top (`coord_flip` places the first level at the
  # bottom), placing the three focal domains at the top.
  cat_levels = c("Remaining categories", "Other products", "Other services",
                 "Vacation travel", "Housing",
                 "Food", "Air travel", "Car & public transport")
  n_cat     = length(cat_levels)
  n_focal   = 3
  sep_y     = n_cat - n_focal + 0.5
  band_idx  = seq(n_cat, 1, by = -2)
  grey_band = "#ECECEC"

  plot_data$category_label  <- factor(plot_data$category_label,  levels = cat_levels)
  plot_data$lifestyle_label <- factor(plot_data$lifestyle_label, levels = c("Car-free", "Flight-free", "Meat-free"))

  x_lim    = max(abs(plot_data$estimate_t), na.rm = TRUE) * 1.05
  x_breaks = pretty(c(-x_lim, x_lim), n = 4)

  make_panel = function(ls, show_y = TRUE, show_bracket = FALSE) {
    df      = plot_data |> filter(lifestyle_label == ls) |> mutate(facet_label = ls)
    yfocal  = which(cat_levels == focal_label_map[[ls]])
    slash_w = x_lim * 0.10

    p = ggplot(df, aes(x = category_label, y = estimate_t, fill = esi_level)) +
      annotate("rect", xmin = band_idx - 0.5, xmax = band_idx + 0.5,
               ymin = -Inf, ymax = Inf, fill = grey_band) +
      geom_col(position = position_dodge(width = 0.7), width = 0.6) +
      geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey20") +
      geom_vline(xintercept = sep_y, linetype = "dotted", linewidth = 0.4, colour = "grey45") +
      annotate("segment", x = yfocal, xend = yfocal,
               y = -slash_w, yend = slash_w, colour = "grey55", linewidth = 0.9) +
      scale_x_discrete(limits = cat_levels, drop = FALSE) +
      facet_wrap(~facet_label) +
      coord_flip(ylim = c(-x_lim, x_lim), clip = "off") +
      scale_y_continuous(breaks = x_breaks, labels = function(x) sprintf("%.1f", x)) +
      scale_fill_manual(values = LIFESTYLE_ESI_SHADES[[ls]], name = NULL, guide = "none") +
      labs(x = NULL,
           y = if (ls == "Flight-free") {
             expression("Difference in indirect emissions (tCO"[2]*"e per person/year)")
           } else {
             NULL
           }) +
      theme_minimal(base_size = 16.5) +
      theme(
        panel.background   = element_blank(),
        panel.border       = element_rect(colour = "grey80", fill = NA, linewidth = 0.3),
        panel.grid.major.y = element_blank(),
        panel.grid.minor   = element_blank(),
        strip.background   = element_rect(fill = LIFESTYLE_COLORS[ls], colour = NA),
        strip.text         = element_text(face = "bold", size = 17.5, colour = "white"),
        axis.text.x        = element_text(size = 14),
        axis.title.x       = element_text(size = 15.5),
        axis.text.y        = if (show_y) element_text(size = 16.5) else element_blank(),
        axis.ticks.y       = if (show_y) element_line() else element_blank(),
        legend.position    = "none",
        plot.margin        = margin(6, if (show_bracket) 175 else 8, 6, if (show_y) 6 else 4)
      )

    if (show_bracket) {
      bx   = x_lim * 1.14
      tick = x_lim * 0.045
      p = p +
        annotate("segment", x = sep_y + 0.1, xend = n_cat + 0.45, y = bx, yend = bx, colour = "grey45", linewidth = 0.4) +
        annotate("segment", x = sep_y + 0.1, xend = sep_y + 0.1,  y = bx, yend = bx - tick, colour = "grey45", linewidth = 0.4) +
        annotate("segment", x = n_cat + 0.45, xend = n_cat + 0.45, y = bx, yend = bx - tick, colour = "grey45", linewidth = 0.4) +
        annotate("text",    x = (sep_y + 0.1 + n_cat + 0.45) / 2, y = bx + tick * 3.0,
                 label = "Focus\ndomains", angle = -90, size = 6.2, colour = "grey35", lineheight = 0.9) +
        annotate("segment", x = 0.55, xend = sep_y - 0.1, y = bx, yend = bx, colour = "grey45", linewidth = 0.4) +
        annotate("segment", x = 0.55, xend = 0.55,        y = bx, yend = bx - tick, colour = "grey45", linewidth = 0.4) +
        annotate("segment", x = sep_y - 0.1, xend = sep_y - 0.1, y = bx, yend = bx - tick, colour = "grey45", linewidth = 0.4) +
        annotate("text",    x = (0.55 + sep_y - 0.1) / 2, y = bx + tick * 3.0,
                 label = "Remaining\nconsumption", angle = -90, size = 6.2, colour = "grey35", lineheight = 0.9)
    }
    p
  }

  legend_plot = ggplot() + xlim(0, 15) + ylim(0, 1) +
    annotate("segment", x = 0.6, xend = 1.2, y = 0.5, yend = 0.5, colour = "grey55", linewidth = 0.9) +
    annotate("text",    x = 1.4, y = 0.5, label = "Direct effect omitted", hjust = 0, fontface = "italic", size = 6.2) +
    annotate("rect",    xmin = 6.8, xmax = 7.4, ymin = 0.34, ymax = 0.66, fill = "#555555") +
    annotate("text",    x = 7.55, y = 0.5, label = "High ESI", hjust = 0, fontface = "italic", size = 6.2) +
    annotate("rect",    xmin = 10.2, xmax = 10.8, ymin = 0.34, ymax = 0.66, fill = "#BBBBBB") +
    annotate("text",    x = 10.95, y = 0.5, label = "Low ESI", hjust = 0, fontface = "italic", size = 6.2) +
    annotate("rect",    xmin = 0.3, xmax = 14.7, ymin = 0.18, ymax = 0.82, color = "grey75", fill = NA, linewidth = 0.4) +
    theme_void() +
    theme(plot.margin = margin(6, 8, 4, 8))

  p_panels = make_panel("Car-free", TRUE) +
             make_panel("Flight-free", FALSE) +
             make_panel("Meat-free", FALSE, show_bracket = TRUE) +
    plot_layout(ncol = 3)

  p = legend_plot / p_panels + plot_layout(heights = c(1.4, 14))
  out_png = file.path(output, "category_decomposition_esi.png")
  ggsave(out_png, plot = p, width = 20.5, height = 9.8, dpi = 300, bg = "white")
  cat("Saved:", out_png, "\n")
})
