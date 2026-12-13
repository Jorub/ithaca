# Basin comparison ordered by higher magnitude-agreement area -----------------
library(data.table)
library(ggplot2)
library(cowplot)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")

# Configuration ---------------------------------------------------------------
output_folder <- file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "exploratory/basin_agreement_consistency")
output_stem <- "basin_agreement_consistency_magnitude_sorted"
agreement_levels <- c("High", "Above average", "Average", "Below average", "Low")
panel_titles <- c("a  Magnitude agreement", "b  Distribution agreement", "c  Basin-grid consistency")

# Use the existing plotted data; only the display order changes ---------------
basins <- fread(file.path(output_folder, "basin_agreement_consistency_summary.csv"),
  colClasses = c(ma_basin = "character"))
areas <- fread(file.path(output_folder, "original_agreement_area_fractions.csv"),
  colClasses = c(ma_basin = "character"))
basins <- basins[order(-magnitude_higher_area_fraction, as.integer(ma_basin))]
basin_order <- basins$ma_basin
stopifnot(!anyDuplicated(basin_order), all(diff(basins$magnitude_higher_area_fraction) <= 0))
basin_labels <- setNames(paste0(basins$basin_name, " (", basins$ma_basin, ")"), basin_order)
basins[, basin_plot := factor(ma_basin, levels = basin_order)]
areas[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
  agreement_class = factor(agreement_class, levels = agreement_levels))]
basins[!is.finite(proportion_joint), retained_count_group := "NA"]
count_levels <- c(retained_count_levels[3:6], "NA")
basins[, retained_count_group := factor(retained_count_group, levels = count_levels)]

# Same three panels, without environmental facets -----------------------------
bar_theme <- theme_fig5 + theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
  axis.text.x = element_blank(), axis.ticks.x = element_blank(),
  plot.title = element_text(face = "bold", size = 11 * manuscript_font_scale),
  legend.position = "right", legend.title = element_text(size = 9 * manuscript_font_scale),
  legend.text = element_text(size = 9 * manuscript_font_scale))
panels <- list()
for (i in seq_along(panel_titles)) {
  if (i <= 2) {
    metric_name <- c("magnitude", "distribution")[i]
    p <- ggplot(areas[metric == metric_name], aes(basin_plot, 100 * area_fraction, fill = agreement_class)) +
      geom_col(width = .8, position = position_stack(reverse = TRUE)) +
      scale_fill_manual(values = color_agreement, limits = agreement_levels, drop = FALSE, name = "Agreement") +
      labs(y = "Area fraction (%)")
  } else {
    p <- ggplot(basins, aes(basin_plot, consistency_pct, fill = retained_count_group)) +
      geom_col(width = .8) +
      geom_point(data = basins[is.finite(proportion_joint) & proportion_joint == 0], aes(y = 0),
        shape = 22, fill = "white", colour = "gray30", size = 1.6, stroke = .2) +
      scale_fill_manual(values = c(retained_count_colours[3:6], "NA" = "gray70"),
        limits = count_levels, drop = FALSE, name = "Retained\nproducts (n)") +
      labs(y = "Consistent retained\npairs (%)")
  }
  p <- p + bar_theme + labs(x = NULL, title = panel_titles[i]) +
    geom_hline(yintercept = c(25, 50, 75), colour = "gray65", linetype = "dashed", linewidth = .25) +
    scale_x_discrete(labels = basin_labels, drop = FALSE) +
    scale_y_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(.025, .02))) +
    coord_cartesian(ylim = c(0, 100))
  if (i == 2) p <- p + theme(legend.position = "none")
  if (i == 3) p <- p + theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1,
    size = 10 * manuscript_font_scale, colour = "gray15", margin = margin(t = 5)),
    axis.ticks.x = element_line(), plot.margin = margin(6, 6, 75, 6))
  stopifnot(identical(as.character(ggplot_build(p)$layout$panel_scales_x[[1]]$get_limits()), basin_order))
  panels[[i]] <- p
}
figure <- plot_grid(plotlist = align_plots(plotlist = panels, align = "v", axis = "lr"),
  ncol = 1, rel_heights = c(1, .9, 1.9))
ggsave(file.path(output_folder, paste0(output_stem, ".png")), figure,
  width = 50, height = 36, units = "cm", dpi = 220, bg = "white")
ggsave(file.path(output_folder, paste0(output_stem, ".pdf")), figure,
  width = 50, height = 36, units = "cm", device = cairo_pdf, bg = "white")
basins[, magnitude_plot_rank := seq_len(.N)]
fwrite(basins, file.path(output_folder, paste0(output_stem, "_summary.csv")))
message("Saved magnitude-sorted comparison; environmental grouping omitted and all three panel orders verified.")
