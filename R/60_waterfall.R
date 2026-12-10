# Render the three waterfall figures from `plot_data` prepared by
# `58_waterfall_data.R` and `non_adopter_baselines.csv` prepared by
# `55_benchmark_baselines.R`. Writes `Waterfall.png`, `Waterfall_pres_main.png`,
# and `Waterfall_pres_esi.png` to `output`.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(patchwork)
})

if (!exists("plot_data") || !"rebound_plot_x" %in% names(plot_data)) {
  source_R("58_waterfall_data.R")
}

# Reuse shared lifestyle palettes from `00_constants.R` and define waterfall
# line styles and theme.
.linetypes_main <- c("Direct effect" = "solid",
                     "Indirect effect" = "dotted",
                     "Re-spending benchmark" = "solid")
.colours_lifestyle    <- LIFESTYLE_COLORS
.colours_esi_combined <- LIFESTYLE_ESI_COLORS
.theme_wf <- function(strip_size = 11, x_size = 11) theme_minimal() + theme(
  strip.background = element_rect(fill = "#f5f5f5", color = NA),
  panel.background = element_rect(fill = "#f5f5f5", color = NA),
  plot.background  = element_rect(fill = "white",   color = NA),
  panel.spacing.y  = unit(0.4, "cm"),
  panel.grid.major.x = element_line(color = "#f5f5f5", linewidth = 0.5),
  panel.grid.major.y = element_blank(),
  panel.grid.minor   = element_blank(),
  strip.text.y.left  = element_text(angle = 0, hjust = 0, vjust = 1,
                                    face = "bold", size = strip_size),
  strip.placement    = "outside",
  strip.switch.pad.grid = unit(0, "cm"),
  legend.position    = "top",
  legend.justification = "left",
  legend.box         = "vertical",
  legend.margin      = margin(l = -10, b = 12),
  legend.spacing.y   = unit(0, "cm"),
  axis.text.y        = element_blank(),
  axis.ticks.y       = element_blank(),
  plot.margin        = margin(t = 20, r = 20, b = 20, l = 20),
  axis.text.x        = element_text(size = x_size)
)

# Build and save the faceted waterfall plot with confidence intervals.
p <- ggplot(plot_data) +
  geom_rect(data = plot_data |> filter(indirect_sign == "positive") |>
              distinct(category, indirect_sign),
            xmin = 0, xmax = Inf, ymin = 0.5, ymax = Inf,
            fill = "#e8f5e9", alpha = 0.25, inherit.aes = FALSE) +
  geom_rect(data = plot_data |> filter(indirect_sign == "negative") |>
              distinct(category, indirect_sign),
            xmin = -Inf, xmax = 0, ymin = 0.5, ymax = Inf,
            fill = "#e8f5e9", alpha = 0.25, inherit.aes = FALSE) +
  geom_vline(xintercept = 0, color = "#2c3e50", linewidth = 0.8) +
  geom_segment(aes(x = direct_ci_low, xend = direct_ci_high,
                   y = y_solid_adjusted, yend = y_solid_adjusted),
               color = "grey45", linewidth = 0.5, alpha = 0.8, na.rm = TRUE) +
  geom_segment(aes(x = baseline, xend = x_mid,
                   y = y_solid_adjusted, yend = y_solid_adjusted,
                   color = color_group, linetype = "Direct effect"),
               linewidth = 1.1, alpha = 0.9) +
  geom_segment(aes(x = x_mid, xend = x_mid,
                   y = y_solid_adjusted, yend = y_solid_adjusted + 0.13, color = color_group),
               linetype = "dotted", linewidth = 0.9, alpha = 0.7) +
  geom_segment(aes(x = x_mid, xend = arrow_start,
                   y = y_solid_adjusted + 0.13, yend = y_solid_adjusted + 0.13,
                   color = color_group, linetype = "Indirect effect"),
               linewidth = 0.85, alpha = 0.85) +
  geom_segment(aes(x = total_ci_low, xend = total_ci_high,
                   y = y_solid_adjusted + 0.13, yend = y_solid_adjusted + 0.13),
               color = "grey45", linewidth = 0.5, alpha = 0.8, na.rm = TRUE) +
  geom_segment(aes(x = arrow_start, xend = x_end,
                   y = y_solid_adjusted + 0.13, yend = y_solid_adjusted + 0.13, color = color_group),
               linetype = "solid", linewidth = 1,
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"), alpha = 0.9) +
  geom_segment(aes(x = rebound_plot_x, xend = rebound_plot_x,
                   y = y_solid_adjusted - 0.07, yend = y_solid_adjusted + 0.07,
                   linetype = "Re-spending benchmark"),
               color = "#CC79A7", linewidth = 1.4, na.rm = TRUE) +
  facet_grid(category ~ ., switch = "y") +
  scale_color_manual(values = .colours_esi_combined, guide = guide_legend(ncol = 3, title = NULL)) +
  scale_linetype_manual(values = .linetypes_main) +
  scale_y_continuous(limits = c(0.5, 1.85), expand = c(0, 0)) +
  scale_x_reverse(breaks = seq(0, 2.5, 0.5),
                  labels = function(x) ifelse(x == 0, "0.0", paste0("\u2212", sprintf("%.1f", x)))) +
  labs(x = expression("Emission differences (OLS model-estimated), CO"[2]*"e"),
       y = NULL, color = NULL, linetype = NULL,
       caption = paste("Thin gray whiskers: 95% confidence intervals.",
                       "Light background: shows emission direction.",
                       "Direct and indirect effects separated vertically to highlight ESI heterogeneity.",
                       sep = "\n")) +
  guides(color = guide_legend(order = 1, override.aes = list(alpha = 1, linewidth = 1.1, linetype = 1)),
         linetype = guide_legend(order = 2,
                                 override.aes = list(color = c("gray40", "gray40", "#CC79A7"),
                                                     linewidth = c(1, 1, 1.4)))) +
  .theme_wf() + theme(axis.line.x = element_line(arrow = arrow(length = unit(0.3, "cm"), ends = "last")),
                      plot.caption = element_text(size = 8.5, color = "#555555",
                                                  hjust = 0, lineheight = 1.3),
                      plot.caption.position = "plot")

ggsave(file.path(output, "Waterfall.png"), p,
       units = "cm", width = 24, height = 14)

# Build the single-panel presentation figure for average lifestyle effects,
# baseline footprints, and the benchmark for proportional re-spending.
baseline_file <- file.path(output, "non_adopter_baselines.csv")
na_b <- read.csv(baseline_file)
m <- c("Car-free" = "no_car", "Flight-free" = "no_flying", "Meat-free" = "no_meat")
baseline_t <- setNames(sapply(names(m),
                              function(c) na_b$raw_mean_co2e[na_b$lifestyle == m[c]] / 1000),
                       names(m))

.lvl_main <- c("Car-free", "Flight-free", "Meat-free")
.yc_main  <- setNames(c(3, 2, 1), .lvl_main)
.grey_box <- "#ECECEC"

pres_main <- plot_data |>
  filter(scenario == "average") |>
  mutate(category = factor(as.character(category), levels = .lvl_main)) |>
  arrange(category) |>
  mutate(
    yc       = .yc_main[as.character(category)],
    base_lab = ifelse(is.na(baseline_t[as.character(category)]), "",
                      sprintf("(%.1f)", baseline_t[as.character(category)])),
    box_lo   = pmin(x_end, rebound_plot_x),
    box_hi   = pmax(x_end, rebound_plot_x),
    diff_val = abs(box_hi - box_lo),
    diff_lab = ifelse(is.na(diff_val), "", sprintf("%.1f", diff_val))
  )

# Compute horizontal coordinates for the reversed axis of reductions and
# panel margins.
x_top          <- ceiling(max(c(pres_main$x_mid, pres_main$x_end, pres_main$rebound_plot_x,
                                pres_main$box_hi), na.rm = TRUE) / 0.5) * 0.5
blk_in         <- x_top * 1.07
blk_out        <- x_top * 1.36
base_x         <- -x_top * 0.04
left_lim_main  <- blk_out * 1.003
right_lim_main <- -x_top * 0.06

# Set vertical offsets from each row center for lines, shaded box, bracket,
# and label.
yo_dir <-  0.00
yo_ind <- -0.12
yo_ben <-  0.13
yo_blo <- -0.23; yo_bhi <- 0.23
yo_brk <-  0.31; yo_num <- 0.41

brk <- pres_main |> filter(diff_lab != "")

p_pres_main <- ggplot(pres_main) +
  geom_hline(yintercept = c(.yc_main - 0.44, .yc_main + 0.44),
             color = "grey75", linewidth = 0.3) +
  geom_rect(aes(xmin = box_lo, xmax = box_hi,
                ymin = yc + yo_blo, ymax = yc + yo_bhi),
            fill = .grey_box, color = NA, na.rm = TRUE) +
  geom_rect(aes(xmin = blk_in, xmax = blk_out, ymin = yc - 0.4, ymax = yc + 0.4,
                fill = category), color = NA) +
  geom_text(aes(x = (blk_in + blk_out) / 2, y = yc, label = category),
            color = "white", fontface = "bold", size = 4.4) +
  geom_vline(xintercept = 0, color = "#2c3e50", linewidth = 0.7) +
  geom_segment(aes(x = 0, xend = x_mid, y = yc + yo_dir, yend = yc + yo_dir,
                   color = category), linewidth = 1.5) +
  geom_segment(aes(x = x_mid, xend = x_mid, y = yc + yo_dir, yend = yc + yo_ind,
                   color = category), linewidth = 1.0) +
  geom_segment(aes(x = x_mid, xend = x_end, y = yc + yo_ind, yend = yc + yo_ind,
                   color = category), linewidth = 1.2, linetype = "22") +
  geom_point(aes(x = x_end, y = yc + yo_ind, fill = category),
             shape = 21, size = 4.2, stroke = 0) +
  geom_segment(aes(x = x_mid, xend = x_mid, y = yc + yo_dir, yend = yc + yo_ben),
               linetype = "12", color = "#333333", linewidth = 0.7, na.rm = TRUE) +
  geom_segment(aes(x = x_mid, xend = rebound_plot_x, y = yc + yo_ben, yend = yc + yo_ben),
               linetype = "12", color = "#333333", linewidth = 0.7, na.rm = TRUE) +
  geom_point(aes(x = rebound_plot_x, y = yc + yo_ben), shape = 18, size = 4,
             color = "#111111", na.rm = TRUE) +
  geom_segment(data = brk, aes(x = box_lo, xend = box_hi,
                               y = yc + yo_brk, yend = yc + yo_brk),
               color = "#555555", linewidth = 0.5) +
  geom_segment(data = brk, aes(x = box_lo, xend = box_lo,
                               y = yc + yo_brk, yend = yc + yo_brk - 0.05),
               color = "#555555", linewidth = 0.5) +
  geom_segment(data = brk, aes(x = box_hi, xend = box_hi,
                               y = yc + yo_brk, yend = yc + yo_brk - 0.05),
               color = "#555555", linewidth = 0.5) +
  geom_text(data = brk, aes(x = (box_lo + box_hi) / 2, y = yc + yo_num, label = diff_lab),
            fontface = "italic", size = 3.8, color = "#333333") +
  geom_text(aes(x = base_x, y = yc, label = base_lab),
            hjust = 0, size = 3.7, color = "grey25") +
  scale_fill_manual(values = .colours_lifestyle, guide = "none") +
  scale_color_manual(values = .colours_lifestyle, guide = "none") +
  scale_x_reverse(breaks = seq(0, x_top, 0.5),
                  labels = function(x) ifelse(x == 0, "0.0", paste0("\u2212", sprintf("%.1f", x))),
                  limits = c(left_lim_main, right_lim_main)) +
  scale_y_continuous(limits = c(0.52, 3.48), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(x = expression(italic("Difference in emission (tCO"[2]*"e per person/year)")),
       y = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_line(color = "#EEEEEE", linewidth = 0.5),
        axis.text.y  = element_blank(), axis.ticks.y = element_blank(),
        axis.title.x = element_text(size = 11),
        plot.margin  = margin(4, 16, 6, 6))

# Build the shared legend in reading order from direct effect to emission
# difference.
legend_plot <- ggplot() + xlim(0, 14.6) + ylim(0, 1) +
  annotate("segment", x = 0.4, xend = 1.3, y = 0.5, yend = 0.5,
           color = "#333333", linewidth = 1.3) +
  annotate("text", x = 1.45, y = 0.5, label = "Direct effect",
           hjust = 0, fontface = "italic", size = 3.8) +
  annotate("segment", x = 3.7, xend = 4.6, y = 0.5, yend = 0.5,
           linetype = "22", color = "#333333", linewidth = 1) +
  annotate("point", x = 3.7, y = 0.5, shape = 16, size = 3, color = "#333333") +
  annotate("text", x = 4.75, y = 0.5, label = "Indirect effect",
           hjust = 0, fontface = "italic", size = 3.8) +
  annotate("segment", x = 7.0, xend = 7.9, y = 0.5, yend = 0.5,
           linetype = "12", color = "#333333", linewidth = 1) +
  annotate("point", x = 7.45, y = 0.5, shape = 18, size = 3.6, color = "#111111") +
  annotate("text", x = 8.05, y = 0.5, label = "Re-spending benchmark",
           hjust = 0, fontface = "italic", size = 3.8) +
  annotate("rect", xmin = 11.7, xmax = 12.4, ymin = 0.34, ymax = 0.66, fill = .grey_box) +
  annotate("text", x = 12.55, y = 0.5, label = "Emission difference",
           hjust = 0, fontface = "italic", size = 3.8) +
  annotate("rect", xmin = 0.1, xmax = 14.5, ymin = 0.18, ymax = 0.82,
           color = "grey75", fill = NA, linewidth = 0.4) +
  theme_void() +
  theme(plot.margin = margin(4, 10, 2, 6))

p_pres_main_full <- legend_plot / p_pres_main + plot_layout(heights = c(1, 13))

ggsave(file.path(output, "Waterfall_pres_main.png"), p_pres_main_full,
       units = "cm", width = 24, height = 10, dpi = 200, bg = "white")

# Build the presentation figure that compares high and low environmental
# self-identity within each lifestyle. The horizontal axis includes positive
# values for emission increases.
.lvl_esi <- c("Car-free", "Flight-free", "Meat-free")
.ctr_esi <- setNames(c(4.6, 3.0, 1.4), .lvl_esi)
.off_esi <- 0.32

pres_esi <- plot_data |>
  filter(scenario %in% c("high_esi", "low_esi")) |>
  mutate(category    = factor(as.character(category), levels = .lvl_esi),
         color_group = paste(as.character(category), label),
         ctr = .ctr_esi[as.character(category)],
         yc  = ctr + if_else(scenario == "high_esi", .off_esi, -.off_esi))

xr_hi     <- max(c(pres_esi$x_mid, pres_esi$x_end), na.rm = TRUE)
xr_lo     <- min(c(pres_esi$x_mid, pres_esi$x_end, 0), na.rm = TRUE)
x_top_e   <- ceiling(xr_hi / 0.5) * 0.5
x_bot_e   <- floor(min(xr_lo, 0) / 0.5) * 0.5
blk_in_e  <- x_top_e * 1.16
blk_out_e <- x_top_e * 1.46
lab_x_e   <- x_top_e * 1.03
right_lim <- min(-0.35, xr_lo - 0.1)

yo_dir_e <-  0.00
yo_ind_e <- -0.13

blocks_e <- data.frame(category = factor(.lvl_esi, levels = .lvl_esi),
                       ctr = .ctr_esi[.lvl_esi])
bands_e  <- pres_esi |>
  filter(scenario == "high_esi") |>
  distinct(category, yc) |>
  mutate(xlo = right_lim, xhi = blk_in_e)

p_pres_esi <- ggplot(pres_esi) +
  geom_rect(data = bands_e,
            aes(xmin = xlo, xmax = xhi, ymin = yc - .off_esi, ymax = yc + .off_esi),
            fill = "#ECECEC", color = NA, inherit.aes = FALSE) +
  geom_hline(yintercept = c(.ctr_esi - 2 * .off_esi, .ctr_esi + 2 * .off_esi),
             color = "grey75", linewidth = 0.3) +
  geom_rect(data = blocks_e,
            aes(xmin = blk_in_e, xmax = blk_out_e,
                ymin = ctr - 2 * .off_esi, ymax = ctr + 2 * .off_esi, fill = category),
            color = NA, inherit.aes = FALSE) +
  geom_text(data = blocks_e,
            aes(x = (blk_in_e + blk_out_e) / 2, y = ctr, label = category),
            color = "white", fontface = "bold", size = 4.4, inherit.aes = FALSE) +
  geom_text(aes(x = lab_x_e, y = yc, label = label),
            hjust = 1, fontface = "italic", size = 3.3, color = "grey35") +
  geom_vline(xintercept = 0, color = "#2c3e50", linewidth = 0.7) +
  geom_segment(aes(x = 0, xend = x_mid, y = yc + yo_dir_e, yend = yc + yo_dir_e,
                   color = color_group), linewidth = 1.4) +
  geom_segment(aes(x = x_mid, xend = x_mid, y = yc + yo_dir_e, yend = yc + yo_ind_e,
                   color = color_group), linewidth = 0.9) +
  geom_segment(aes(x = x_mid, xend = x_end, y = yc + yo_ind_e, yend = yc + yo_ind_e,
                   color = color_group), linewidth = 1.1, linetype = "22") +
  geom_point(aes(x = x_end, y = yc + yo_ind_e, fill = color_group),
             shape = 21, size = 4, stroke = 0) +
  scale_color_manual(values = .colours_esi_combined, guide = "none") +
  scale_fill_manual(values = c(.colours_lifestyle, .colours_esi_combined), guide = "none") +
  scale_x_reverse(breaks = seq(x_bot_e, x_top_e, 0.5),
                  labels = function(x) ifelse(x == 0, "0.0",
                    ifelse(x > 0, paste0("\u2212", sprintf("%.1f", x)),
                           paste0("+", sprintf("%.1f", abs(x))))),
                  limits = c(blk_out_e * 1.003, right_lim),
                  expand = expansion(mult = c(0.015, 0.015))) +
  scale_y_continuous(limits = c(0.62, 5.38), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(x = expression(italic("Difference in emission (tCO"[2]*"e per person/year)")),
       y = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_line(color = "#EEEEEE", linewidth = 0.5),
        axis.text.y  = element_blank(), axis.ticks.y = element_blank(),
        axis.title.x = element_text(size = 11),
        plot.margin  = margin(4, 16, 6, 6))

legend_esi <- ggplot() + xlim(0, 14.6) + ylim(0, 1) +
  annotate("segment", x = 9.0, xend = 9.9, y = 0.5, yend = 0.5,
           linetype = "22", color = "#333333", linewidth = 1) +
  annotate("point", x = 9.0, y = 0.5, shape = 16, size = 3, color = "#333333") +
  annotate("text", x = 10.05, y = 0.5, label = "Indirect effect",
           hjust = 0, fontface = "italic", size = 3.8) +
  annotate("segment", x = 12.2, xend = 13.1, y = 0.5, yend = 0.5,
           color = "#333333", linewidth = 1.3) +
  annotate("text", x = 13.25, y = 0.5, label = "Direct effect",
           hjust = 0, fontface = "italic", size = 3.8) +
  annotate("rect", xmin = 8.5, xmax = 14.5, ymin = 0.18, ymax = 0.82,
           color = "grey75", fill = NA, linewidth = 0.4) +
  theme_void() +
  theme(plot.margin = margin(4, 10, 2, 6))

p_pres_esi_full <- legend_esi / p_pres_esi + plot_layout(heights = c(1, 13))

ggsave(file.path(output, "Waterfall_pres_esi.png"), p_pres_esi_full,
       units = "cm", width = 22, height = 10, dpi = 200, bg = "white")
