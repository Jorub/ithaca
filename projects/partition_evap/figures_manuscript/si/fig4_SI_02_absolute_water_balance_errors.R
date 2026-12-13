# Figure 4 SI 02: absolute water-balance errors and agreement ----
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
regressions <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                 "water_balance_agreement_regressions.rds"))
regression_predictions <- regressions$predictions
regression_statistics <- regressions$statistics
regression_labels <- regressions$plot_labels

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

absolute_plot_data <- melt(
  basin_data[, c("ma_basin", "dataset", "absolute_RE", metric_columns),
             with = FALSE],
  id.vars = c("ma_basin", "dataset", "absolute_RE"),
  measure.vars = metric_columns,
  variable.name = "agreement_metric", value.name = "agreement_value"
)
median_absolute_data <- melt(
  basin_summary[, c("ma_basin", "absolute_median_RE", "median_wb_class",
                    metric_columns), with = FALSE],
  id.vars = c("ma_basin", "absolute_median_RE", "median_wb_class"),
  measure.vars = metric_columns,
  variable.name = "agreement_metric", value.name = "agreement_value"
)

scatter_theme <- theme_fig5 + theme(
  legend.position = "none",
  axis.title = element_text(size = 9 * manuscript_font_scale),
  axis.text = element_text(size = 9 * manuscript_font_scale),
  plot.title = element_text(size = 11 * manuscript_font_scale, face = "bold", hjust = 0),
  plot.title.position = "plot",
  plot.margin = margin(5, 8, 8, 8)
)

# Panels e-h: absolute errors of products and the ensemble median ----
fig_absolute_magnitude_area <- ggplot() +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = wb_tolerance,
           fill = "gray90", alpha = .6) +
  geom_hline(yintercept = wb_tolerance, linetype = "dashed",
             color = "gray40", linewidth = 0.35) +
  geom_ribbon(
    data = regression_predictions[plot_metric == "rel_high_pct" & dataset == "All products"],
    aes(x = plot_x, ymin = plot_lower, ymax = plot_upper),
    fill = "gray45", alpha = .15
  ) +
  geom_ribbon(
    data = regression_predictions[plot_metric == "rel_high_pct" & dataset == "Ensemble median"],
    aes(x = plot_x, ymin = plot_lower, ymax = plot_upper),
    fill = "#0072B2", alpha = .12
  ) +
  geom_line(
    data = regression_predictions[plot_metric == "rel_high_pct" & dataset == "All products"],
    aes(x = plot_x, y = plot_fit, group = dataset),
    colour = "gray35", linewidth = .7
  ) +
  geom_line(
    data = regression_predictions[plot_metric == "rel_high_pct" & dataset == "Ensemble median"],
    aes(x = plot_x, y = plot_fit), colour = "#0072B2", linewidth = .7
  ) +
  geom_text(
    data = regression_labels[plot_metric == "rel_high_pct"],
    aes(x = Inf, y = Inf, label = plot_label), hjust = 1.05, vjust = 1.4,
    size = 2.8 * manuscript_font_scale, colour = "gray20"
  ) +
  geom_point(
    data = absolute_plot_data[agreement_metric == "rel_high_pct"],
    aes(x = agreement_value, y = absolute_RE),
    color = "gray40", alpha = .65, size = 1.4
  ) +
  geom_point(
    data = median_absolute_data[agreement_metric == "rel_high_pct"],
    aes(x = agreement_value, y = absolute_median_RE,
        fill = median_wb_class),
    shape = 21, color = "gray20", size = 2.1, stroke = 0.25
  ) +
  scale_fill_manual(values = wb_cols, limits = wb_levels, drop = FALSE) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "e", x = "Area fraction of higher magnitude agreement (%)",
       y = "Absolute relative error (%)") +
  scatter_theme

fig_absolute_sIQR <- ggplot() +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = wb_tolerance,
           fill = "gray90", alpha = .6) +
  geom_hline(yintercept = wb_tolerance, linetype = "dashed",
             color = "gray40", linewidth = 0.35) +
  geom_ribbon(
    data = regression_predictions[plot_metric == "sIQR" & dataset == "All products"],
    aes(x = plot_x, ymin = plot_lower, ymax = plot_upper),
    fill = "gray45", alpha = .15
  ) +
  geom_ribbon(
    data = regression_predictions[plot_metric == "sIQR" & dataset == "Ensemble median"],
    aes(x = plot_x, ymin = plot_lower, ymax = plot_upper),
    fill = "#0072B2", alpha = .12
  ) +
  geom_line(
    data = regression_predictions[plot_metric == "sIQR" & dataset == "All products"],
    aes(x = plot_x, y = plot_fit, group = dataset),
    colour = "gray35", linewidth = .7
  ) +
  geom_line(
    data = regression_predictions[plot_metric == "sIQR" & dataset == "Ensemble median"],
    aes(x = plot_x, y = plot_fit), colour = "#0072B2", linewidth = .7
  ) +
  geom_text(
    data = regression_labels[plot_metric == "sIQR"],
    aes(x = Inf, y = Inf, label = plot_label), hjust = 1.05, vjust = 1.4,
    size = 2.8 * manuscript_font_scale, colour = "gray20"
  ) +
  geom_point(
    data = absolute_plot_data[agreement_metric == "sIQR"],
    aes(x = agreement_value, y = absolute_RE),
    color = "gray40", alpha = .65, size = 1.4
  ) +
  geom_point(
    data = median_absolute_data[agreement_metric == "sIQR"],
    aes(x = agreement_value, y = absolute_median_RE,
        fill = median_wb_class),
    shape = 21, color = "gray20", size = 2.1, stroke = 0.25
  ) +
  scale_fill_manual(values = wb_cols, limits = wb_levels, drop = FALSE) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "f", x = "Basin sIQR",
       y = "Absolute relative error (%)") +
  scatter_theme

fig_absolute_distribution_area <- ggplot() +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = wb_tolerance,
           fill = "gray90", alpha = .6) +
  geom_hline(yintercept = wb_tolerance, linetype = "dashed",
             color = "gray40", linewidth = 0.35) +
  geom_ribbon(
    data = regression_predictions[plot_metric == "dist_high_pct" & dataset == "All products"],
    aes(x = plot_x, ymin = plot_lower, ymax = plot_upper),
    fill = "gray45", alpha = .15
  ) +
  geom_ribbon(
    data = regression_predictions[plot_metric == "dist_high_pct" & dataset == "Ensemble median"],
    aes(x = plot_x, ymin = plot_lower, ymax = plot_upper),
    fill = "#0072B2", alpha = .12
  ) +
  geom_line(
    data = regression_predictions[plot_metric == "dist_high_pct" & dataset == "All products"],
    aes(x = plot_x, y = plot_fit, group = dataset),
    colour = "gray35", linewidth = .7
  ) +
  geom_line(
    data = regression_predictions[plot_metric == "dist_high_pct" & dataset == "Ensemble median"],
    aes(x = plot_x, y = plot_fit), colour = "#0072B2", linewidth = .7
  ) +
  geom_text(
    data = regression_labels[plot_metric == "dist_high_pct"],
    aes(x = Inf, y = Inf, label = plot_label), hjust = 1.05, vjust = 1.4,
    size = 2.8 * manuscript_font_scale, colour = "gray20"
  ) +
  geom_point(
    data = absolute_plot_data[agreement_metric == "dist_high_pct"],
    aes(x = agreement_value, y = absolute_RE),
    color = "gray40", alpha = .65, size = 1.4
  ) +
  geom_point(
    data = median_absolute_data[agreement_metric == "dist_high_pct"],
    aes(x = agreement_value, y = absolute_median_RE,
        fill = median_wb_class),
    shape = 21, color = "gray20", size = 2.1, stroke = 0.25
  ) +
  scale_fill_manual(values = wb_cols, limits = wb_levels, drop = FALSE) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "g", x = "Area fraction of higher distribution agreement (%)",
       y = "Absolute relative error (%)") +
  scatter_theme

fig_absolute_distribution_basin <- ggplot() +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = wb_tolerance,
           fill = "gray90", alpha = .6) +
  geom_hline(yintercept = wb_tolerance, linetype = "dashed",
             color = "gray40", linewidth = 0.35) +
  geom_ribbon(
    data = regression_predictions[plot_metric == "basin_match_pct" & dataset == "All products"],
    aes(x = plot_x, ymin = plot_lower, ymax = plot_upper),
    fill = "gray45", alpha = .15
  ) +
  geom_ribbon(
    data = regression_predictions[plot_metric == "basin_match_pct" & dataset == "Ensemble median"],
    aes(x = plot_x, ymin = plot_lower, ymax = plot_upper),
    fill = "#0072B2", alpha = .12
  ) +
  geom_line(
    data = regression_predictions[plot_metric == "basin_match_pct" & dataset == "All products"],
    aes(x = plot_x, y = plot_fit, group = dataset),
    colour = "gray35", linewidth = .7
  ) +
  geom_line(
    data = regression_predictions[plot_metric == "basin_match_pct" & dataset == "Ensemble median"],
    aes(x = plot_x, y = plot_fit), colour = "#0072B2", linewidth = .7
  ) +
  geom_text(
    data = regression_labels[plot_metric == "basin_match_pct"],
    aes(x = Inf, y = Inf, label = plot_label), hjust = 1.05, vjust = 1.4,
    size = 2.8 * manuscript_font_scale, colour = "gray20"
  ) +
  geom_point(
    data = absolute_plot_data[agreement_metric == "basin_match_pct"],
    aes(x = agreement_value, y = absolute_RE),
    color = "gray40", alpha = .65, size = 1.4
  ) +
  geom_point(
    data = median_absolute_data[agreement_metric == "basin_match_pct"],
    aes(x = agreement_value, y = absolute_median_RE,
        fill = median_wb_class),
    shape = 21, color = "gray20", size = 2.1, stroke = 0.25
  ) +
  scale_fill_manual(values = wb_cols, limits = wb_levels, drop = FALSE) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "h", x = "Basin distribution match ratio (%)",
       y = "Absolute relative error (%)") +
  scatter_theme
# Four absolute-error comparisons retained as a dedicated SI figure ----
figure <- ggarrange(
  fig_absolute_magnitude_area + labs(title = "a"),
  fig_absolute_sIQR + labs(title = "b", y = NULL),
  fig_absolute_distribution_area + labs(title = "c"),
  fig_absolute_distribution_basin + labs(title = "d", y = NULL),
  ncol = 2, nrow = 2, align = "hv", legend = "none")
save_manuscript_figure(figure, file.path(paths$si, "fig4_SI_02_absolute_water_balance_errors"),
                       c(figure_widths, 24))
