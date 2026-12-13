# Figure 4: agreement and water-balance accuracy ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
wb_tolerance <- 0.10
wb_levels <- c("Below -10%", "Within 10%", "Above +10%")
wb_cols <- c("Below -10%" = fig5_col_low, "Within 10%" = "#4DAF4A",
             "Above +10%" = fig5_col_high)

# Prepared accuracy summaries -------------------------------------------------
accuracy <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_accuracy_summary.rds"))
basin_data <- accuracy$products
basin_summary <- accuracy$basins
acceptance_counts <- accuracy$acceptance_counts
# Plot data ----
metric_columns <- c(
  "rel_high_pct", "sIQR", "dist_high_pct", "basin_match_pct"
)
basin_data[, rel_high_pct := rel_da_higher * 100]
basin_data[, dist_high_pct := dist_da_higher * 100]
basin_data[, joint_high_pct := joint_da_higher * 100]
basin_data[, basin_match_pct := basin_match_ratio * 100]
basin_summary[, rel_high_pct := rel_da_higher * 100]
basin_summary[, dist_high_pct := dist_da_higher * 100]
basin_summary[, joint_high_pct := joint_da_higher * 100]
basin_summary[, basin_match_pct := basin_match_ratio * 100]

median_plot_data <- melt(
  basin_summary[, .(
    ma_basin, median_RE, median_wb_class,
    joint_high_pct, sIQR, basin_match_pct
  )],
  id.vars = c("ma_basin", "median_RE", "median_wb_class"),
  measure.vars = c("joint_high_pct", "sIQR", "basin_match_pct"),
  variable.name = "agreement_metric", value.name = "agreement_value"
)

signed_plot_data <- melt(
  basin_data[, .(ma_basin, dataset, mean_RE, joint_high_pct, sIQR, basin_match_pct)],
  id.vars = c("ma_basin", "dataset", "mean_RE"),
  measure.vars = c("joint_high_pct", "sIQR", "basin_match_pct"),
  variable.name = "agreement_metric", value.name = "agreement_value"
)

# Existing accepted-product counts: one observation per basin ----
count_plot_data <- melt(
  basin_summary[, c("ma_basin", "N_products", "N_within_tolerance", metric_columns), with = FALSE],
  id.vars = c("ma_basin", "N_products", "N_within_tolerance"),
  measure.vars = metric_columns, variable.name = "agreement_metric", value.name = "agreement_value"
)

scatter_theme <- theme_fig5 + theme(
  legend.position = "none",
  axis.title = element_text(size = 9 * manuscript_font_scale),
  axis.text = element_text(size = 9 * manuscript_font_scale),
  plot.title = element_text(size = 11 * manuscript_font_scale, face = "bold", hjust = 0),
  plot.title.position = "plot",
  plot.margin = margin(5, 8, 8, 8)
)

# Panels a-c: signed errors of products and the ensemble median ----
fig_median_joint <- ggplot(
  median_plot_data[agreement_metric == "joint_high_pct"],
  aes(x = agreement_value, y = median_RE)
) +
  annotate("rect", xmin = -Inf, xmax = Inf,
           ymin = -wb_tolerance, ymax = wb_tolerance,
           fill = "gray90", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray45", linewidth = 0.3) +
  geom_hline(yintercept = c(-wb_tolerance, wb_tolerance),
             color = "gray60", linewidth = 0.25) +
  geom_point(
    data = signed_plot_data[agreement_metric == "joint_high_pct"],
    aes(x = agreement_value, y = mean_RE), inherit.aes = FALSE,
    colour = "gray65", alpha = .65, size = 1.4
  ) +
  geom_point(aes(fill = median_wb_class), shape = 21,
             color = "gray20", size = 2.3, stroke = 0.25) +
  scale_fill_manual(values = wb_cols, limits = wb_levels, drop = FALSE) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "b", x = "Area fraction of higher joint agreement (%)",
       y = NULL) +
  scatter_theme

fig_median_sIQR <- ggplot(
  median_plot_data[agreement_metric == "sIQR"],
  aes(x = agreement_value, y = median_RE)
) +
  annotate("rect", xmin = -Inf, xmax = Inf,
           ymin = -wb_tolerance, ymax = wb_tolerance,
           fill = "gray90", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray45", linewidth = 0.3) +
  geom_hline(yintercept = c(-wb_tolerance, wb_tolerance),
             color = "gray60", linewidth = 0.25) +
  geom_point(
    data = signed_plot_data[agreement_metric == "sIQR"],
    aes(x = agreement_value, y = mean_RE), inherit.aes = FALSE,
    colour = "gray65", alpha = .65, size = 1.4
  ) +
  geom_point(aes(fill = median_wb_class), shape = 21,
             color = "gray20", size = 2.3, stroke = 0.25) +
  scale_fill_manual(values = wb_cols, limits = wb_levels, drop = FALSE) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "c", x = "Basin sIQR",
       y = NULL) +
  scatter_theme

fig_median_distribution <- ggplot(
  median_plot_data[agreement_metric == "basin_match_pct"],
  aes(x = agreement_value, y = median_RE)
) +
  annotate("rect", xmin = -Inf, xmax = Inf,
           ymin = -wb_tolerance, ymax = wb_tolerance,
           fill = "gray90", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray45", linewidth = 0.3) +
  geom_hline(yintercept = c(-wb_tolerance, wb_tolerance),
             color = "gray60", linewidth = 0.25) +
  geom_point(
    data = signed_plot_data[agreement_metric == "basin_match_pct"],
    aes(x = agreement_value, y = mean_RE), inherit.aes = FALSE,
    colour = "gray65", alpha = .65, size = 1.4
  ) +
  geom_point(aes(fill = median_wb_class), shape = 21,
             color = "gray20", size = 2.3, stroke = 0.25) +
  scale_fill_manual(values = wb_cols, limits = wb_levels, drop = FALSE) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "d", x = "Basin distribution match ratio (%)",
       y = NULL) +
  scatter_theme

# Panels d-g: product counts within the water-balance range ----
count_axis_labels <- c("Area fraction of higher magnitude agreement (%)", "Basin sIQR",
                       "Area fraction of higher distribution agreement (%)",
                       "Basin distribution match ratio (%)")
count_panels <- vector("list", length(metric_columns))
for (i in seq_along(metric_columns)) {
  count_panels[[i]] <- ggplot(count_plot_data[agreement_metric == metric_columns[i]],
                              aes(agreement_value, N_within_tolerance)) +
    geom_point(shape = 21, fill = "#0072B2", colour = "gray20",
               size = 2.7, stroke = .3, alpha = .8) +
    scale_y_continuous(breaks = 0:max(basin_summary$N_products),
      limits = c(0, max(basin_summary$N_products)), expand = expansion(mult = c(.025, .04))) +
    labs(title = letters[i + 3], x = count_axis_labels[i],
         y = if (i %% 2 == 1) "Products within 10%\nof water balance (n)" else NULL) +
    scatter_theme + theme(panel.grid.major = element_line(colour = "gray90"))
}

# Figure layout ----
median_row <- ggarrange(fig_median_joint + labs(title = "a"),
                        fig_median_sIQR + labs(title = "b"),
                        fig_median_distribution + labs(title = "c"),
                        ncol = 3, align = "hv", legend = "none")
median_row <- annotate_figure(median_row,
  left = text_grob("Relative water-balance error (%)", rot = 90, size = 9 * manuscript_font_scale))
count_rows <- ggarrange(plotlist = count_panels, ncol = 2, nrow = 2, align = "hv", legend = "none")
fig4 <- ggarrange(median_row, count_rows, ncol = 1, heights = c(1, 1.8))
save_manuscript_figure(fig4, file.path(paths$main, "fig4_agreement_water_balance"),
                       c(figure_widths, 27))
