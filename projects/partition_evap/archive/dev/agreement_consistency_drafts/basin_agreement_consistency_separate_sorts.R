# Magnitude and distribution comparisons, each in its own agreement order ------
library(data.table)
library(ggplot2)
library(cowplot)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")

# Configuration ---------------------------------------------------------------
output_folder <- file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "exploratory/basin_agreement_consistency")
output_stem <- "basin_agreement_consistency_separate_sorts"
agreement_levels <- c("High", "Above average", "Average", "Below average", "Low")
metrics <- c("magnitude", "distribution")
metric_labels <- c(magnitude = "Magnitude agreement", distribution = "Distribution agreement")
count_levels <- c(retained_count_levels[3:6], "NA")

# Existing fractions and consistency; sort each comparison independently ------
basin_source <- fread(file.path(output_folder, "basin_agreement_consistency_summary.csv"),
  colClasses = c(ma_basin = "character"))
area_source <- fread(file.path(output_folder, "original_agreement_area_fractions.csv"),
  colClasses = c(ma_basin = "character"))
bar_theme <- theme_fig5 + theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
  axis.text.x = element_blank(), axis.ticks.x = element_blank(),
  plot.title = element_text(face = "bold", size = 11 * manuscript_font_scale),
  legend.position = "right", legend.title = element_text(size = 9 * manuscript_font_scale),
  legend.text = element_text(size = 9 * manuscript_font_scale))
panels <- list()
orders <- list()
for (metric_index in seq_along(metrics)) {
  metric_name <- metrics[metric_index]
  sort_column <- paste0(metric_name, "_higher_area_fraction")
  basins <- copy(basin_source)
  basins <- basins[order(-get(sort_column), as.integer(ma_basin))]
  basin_order <- basins$ma_basin
  stopifnot(!anyDuplicated(basin_order), all(diff(basins[[sort_column]]) <= 0))
  basin_labels <- setNames(paste0(basins$basin_name, " (", basins$ma_basin, ")"), basin_order)
  basins[, basin_plot := factor(ma_basin, levels = basin_order)]
  basins[!is.finite(proportion_joint), retained_count_group := "NA"]
  basins[, retained_count_group := factor(retained_count_group, levels = count_levels)]
  areas <- copy(area_source[metric == metric_name])
  areas[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
    agreement_class = factor(agreement_class, levels = agreement_levels))]
  for (panel_type in 1:2) {
    panel_index <- 2 * (metric_index - 1) + panel_type
    if (panel_type == 1) {
      p <- ggplot(areas, aes(basin_plot, 100 * area_fraction, fill = agreement_class)) +
        geom_col(width = .8, position = position_stack(reverse = TRUE)) +
        scale_fill_manual(values = color_agreement, limits = agreement_levels, drop = FALSE, name = "Agreement") +
        labs(y = "Area fraction (%)", title = paste(letters[panel_index], metric_labels[[metric_name]]))
    } else {
      p <- ggplot(basins, aes(basin_plot, consistency_pct, fill = retained_count_group)) +
        geom_col(width = .8) +
        geom_point(data = basins[is.finite(proportion_joint) & proportion_joint == 0], aes(y = 0),
          shape = 22, fill = "white", colour = "gray30", size = 1.6, stroke = .2) +
        scale_fill_manual(values = c(retained_count_colours[3:6], "NA" = "gray70"),
          limits = count_levels, drop = FALSE, name = "Retained\nproducts (n)") +
        labs(y = "Consistent retained\npairs (%)", title = paste(letters[panel_index], "Basin-grid consistency"))
    }
    p <- p + bar_theme + labs(x = NULL) +
      geom_hline(yintercept = c(25, 50, 75), colour = "gray65", linetype = "dashed", linewidth = .25) +
      scale_x_discrete(labels = basin_labels, drop = FALSE) +
      scale_y_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(.025, .02))) +
      coord_cartesian(ylim = c(0, 100))
    if (panel_type == 2) p <- p + theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1,
      size = 10 * manuscript_font_scale, colour = "gray15", margin = margin(t = 5)),
      axis.ticks.x = element_line(), plot.margin = margin(6, 6, 50, 6))
    stopifnot(identical(as.character(ggplot_build(p)$layout$panel_scales_x[[1]]$get_limits()), basin_order))
    panels[[panel_index]] <- p
  }
  orders[[metric_name]] <- basins[, .(sorting_metric = metric_name, plot_rank = seq_len(.N),
    ma_basin, basin_name, higher_agreement_area_fraction = get(sort_column), proportion_joint, N_retained)]
}
figure <- plot_grid(plotlist = align_plots(plotlist = panels, align = "v", axis = "lr"),
  ncol = 1, rel_heights = c(1, 1.85, 1, 1.85))
ggsave(file.path(output_folder, paste0(output_stem, ".png")), figure,
  width = 50, height = 50, units = "cm", dpi = 180, bg = "white")
ggsave(file.path(output_folder, paste0(output_stem, ".pdf")), figure,
  width = 50, height = 50, units = "cm", device = cairo_pdf, bg = "white")
fwrite(rbindlist(orders), file.path(output_folder, paste0(output_stem, "_orders.csv")))
message("Saved both independently sorted comparisons in one figure; each agreement/consistency pair has identical basin order.")
