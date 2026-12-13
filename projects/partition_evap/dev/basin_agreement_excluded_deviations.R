# Agreement and excluded-product deviations in the two SI Figure 6 orders ----
library(data.table)
library(ggplot2)
library(cowplot)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
output_folder <- file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "exploratory", "agreement_excluded_deviations")
output_stem <- "basin_agreement_excluded_deviations"
agreement_levels <- c("High", "Above average", "Average", "Below average", "Low")
metrics <- c("magnitude", "distribution")
metric_labels <- c(magnitude = "Magnitude agreement", distribution = "Distribution agreement")

# Prepared agreement fractions and Figure 5 excluded-product shares ----
basin_source <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "basin_product_retention_counts.rds")))
reference <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "high_agreement_ma_basins_area.rds")))
basin_source[, ma_basin := as.character(ma_basin)]
reference[, ma_basin := as.character(ma_basin)]
basin_source <- merge(basin_source, reference[, .(ma_basin,
  magnitude_higher_area_fraction = rel_da_higher,
  distribution_higher_area_fraction = dist_da_higher)], by = "ma_basin", all.x = TRUE)
stopifnot(!anyDuplicated(basin_source$ma_basin),
  all(is.finite(basin_source$magnitude_higher_area_fraction)),
  all(is.finite(basin_source$distribution_higher_area_fraction)),
  all(abs(abs(basin_source[N_excluded > 0]$share_below) +
    basin_source[N_excluded > 0]$share_above - 1) < 1e-12))
area_source <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "basin_agreement_class_fractions.rds")))
area_source[, ma_basin := as.character(ma_basin)]
if (any(area_source$agreement_class == "Unavailable")) agreement_levels <- c(agreement_levels, "Unavailable")

bar_theme <- theme_fig5 + theme(
  panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
  axis.text.x = element_blank(), axis.ticks.x = element_blank(),
  plot.title = element_text(face = "bold", size = 11 * manuscript_font_scale),
  legend.position = "right", legend.title = element_text(size = 9 * manuscript_font_scale),
  legend.text = element_text(size = 9 * manuscript_font_scale)
)
panels <- list()
orders <- list()
for (metric_index in seq_along(metrics)) {
  metric_name <- metrics[metric_index]
  sort_column <- paste0(metric_name, "_higher_area_fraction")
  basins <- copy(basin_source)
  basins <- basins[order(-get(sort_column), as.integer(ma_basin))]
  basin_order <- basins$ma_basin
  basin_labels <- setNames(paste0(basins$basin_name, " (", basins$ma_basin, ")"), basin_order)
  basins[, basin_plot := factor(ma_basin, levels = basin_order)]
  areas <- copy(area_source[metric == metric_name])
  areas[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
    agreement_class = factor(agreement_class, levels = agreement_levels))]
  bars <- melt(basins, id.vars = c("ma_basin", "basin_plot"),
    measure.vars = c("share_below", "share_above"), variable.name = "direction", value.name = "share")
  bars[, direction := factor(direction, levels = c("share_below", "share_above"),
    labels = c("Below -10%", "Above +10%"))]

  panel_index <- 2 * metric_index - 1
  agreement <- ggplot(areas, aes(basin_plot, 100 * area_fraction, fill = agreement_class)) +
    geom_col(width = .8, position = position_stack(reverse = TRUE)) +
    geom_hline(yintercept = c(25, 50, 75), colour = "gray65", linetype = "dashed", linewidth = .25) +
    scale_fill_manual(values = c(color_agreement, Unavailable = "gray70"),
      limits = agreement_levels, drop = FALSE, name = "Agreement") +
    scale_y_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(.025, .02))) +
    coord_cartesian(ylim = c(0, 100)) +
    labs(x = NULL, y = "Area fraction (%)", title = paste(letters[panel_index], metric_labels[[metric_name]])) +
    bar_theme

  deviations <- ggplot(bars[is.finite(share)], aes(basin_plot, 100 * share, fill = direction)) +
    geom_col(width = .8) +
    geom_hline(yintercept = c(-50, 50), colour = "gray80", linetype = "dashed", linewidth = .25) +
    geom_hline(yintercept = 0, colour = "gray25", linewidth = .3) +
    geom_text(data = basins[N_excluded == 0], aes(basin_plot, 0, label = "0"),
      inherit.aes = FALSE, colour = "gray45", size = 2.5 * manuscript_font_scale) +
    scale_fill_manual(values = c("Below -10%" = fig5_col_low, "Above +10%" = fig5_col_high),
      labels = c("Below -10%" = "Underestimates water balance by >10%",
                 "Above +10%" = "Overestimates water balance by >10%"), drop = FALSE, name = NULL) +
    scale_y_continuous(limits = c(-100, 100), breaks = seq(-100, 100, 50),
      labels = c("100", "50", "0", "50", "100"), expand = expansion(mult = c(.025, .02))) +
    labs(x = NULL, y = "Excluded products (%)",
      title = paste(letters[panel_index + 1], "Over- and underestimation among excluded products")) +
    bar_theme + theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1,
      size = 10 * manuscript_font_scale, colour = "gray15", margin = margin(t = 5)),
      axis.ticks.x = element_line(), plot.margin = margin(6, 6, 50, 6))

  for (p in list(agreement, deviations)) {
    p <- p + scale_x_discrete(labels = basin_labels, drop = FALSE)
    stopifnot(identical(as.character(ggplot_build(p)$layout$panel_scales_x[[1]]$get_limits()), basin_order))
    panels[[length(panels) + 1]] <- p
  }
  orders[[metric_name]] <- basins[, .(sorting_metric = metric_name, plot_rank = seq_len(.N),
    ma_basin, basin_name, higher_agreement_area_fraction = get(sort_column),
    N_retained, N_excluded, share_below, share_above)]
}
figure <- plot_grid(plotlist = align_plots(plotlist = panels, align = "v", axis = "lr"),
  ncol = 1, rel_heights = c(1, 1.85, 1, 1.85))
save_manuscript_figure(figure, file.path(output_folder, output_stem), c(50, 50))
fwrite(rbindlist(orders), file.path(output_folder, paste0(output_stem, "_orders.csv")))
message("Saved companion figure; basin ordering and excluded-product shares verified.")
