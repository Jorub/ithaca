# Original Figure 2 agreement alongside post-filter basin-grid consistency ----
library(data.table)
library(ggplot2)
library(cowplot)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")

# Configuration ---------------------------------------------------------------
output_folder <- file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "exploratory/basin_agreement_consistency")
metric_columns <- c(magnitude = "rel_dataset_agreement", distribution = "dist_dataset_agreement")
agreement_levels <- c("High", "Above average", "Average", "Below average", "Low")
higher_levels <- c("High", "Above average")
panel_titles <- c("a  Magnitude agreement", "b  Distribution agreement",
  "c  Basin-grid consistency")

# Preserve the Figure 6 environmental groups and exact within-group order -----
inputs <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_environmental_composition.rds"))
basins <- copy(as.data.table(inputs$basin_summary))
basins[, ma_basin := as.character(ma_basin)]
setorder(basins, grouped_rank)
basin_order <- basins$ma_basin
group_code_levels <- as.character(inputs$group_sizes$group_code)
basins[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
  group_code = factor(group_code, levels = group_code_levels))]
basin_labels <- setNames(paste0(basins$basin_name, " (", basins$ma_basin, ")"), basins$ma_basin)
stopifnot(!anyDuplicated(basins$ma_basin), !anyDuplicated(basins$grouped_rank))

# Original full-ensemble classes: no recalculation or reclassification ---------
grid <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "dataset_agreement_grid_wise.rds")))
grid[, ma_basin := as.character(ma_basin)]
grid <- grid[ma_basin %in% basin_order, c("lon", "lat", "ma_basin", "area", unname(metric_columns)), with = FALSE]
stopifnot(!anyDuplicated(grid[, .(lon, lat)]), all(is.finite(grid$area) & grid$area > 0),
  setequal(grid$ma_basin, basin_order))
grid[, (unname(metric_columns)) := lapply(.SD, as.character), .SDcols = unname(metric_columns)]
area_totals <- grid[, .(assessed_area = sum(area), N_grid_cells = .N), ma_basin]
areas <- melt(grid, id.vars = c("ma_basin", "area"), measure.vars = unname(metric_columns),
  variable.name = "metric", value.name = "agreement_class", variable.factor = FALSE)
areas[, metric := names(metric_columns)[match(metric, metric_columns)]]
areas[is.na(agreement_class), agreement_class := "Unavailable"]
stopifnot(all(areas$agreement_class %in% c(agreement_levels, "Unavailable")))
if (any(areas$agreement_class == "Unavailable")) agreement_levels <- c(agreement_levels, "Unavailable")
areas <- areas[, .(class_area = sum(area)), .(ma_basin, metric, agreement_class)]
areas <- merge(CJ(ma_basin = basin_order, metric = names(metric_columns), agreement_class = agreement_levels),
  areas, by = c("ma_basin", "metric", "agreement_class"), all.x = TRUE)
areas[is.na(class_area), class_area := 0]
areas <- merge(areas, area_totals, by = "ma_basin", all.x = TRUE)
areas[, area_fraction := class_area / assessed_area]
stopifnot(all(abs(areas[, sum(area_fraction), .(ma_basin, metric)]$V1 - 1) < 1e-10))

# Cross-check against the existing Figure 2 basin summaries --------------------
higher <- areas[, .(higher_area_fraction = sum(area_fraction[agreement_class %in% higher_levels])), .(ma_basin, metric)]
higher <- dcast(higher, ma_basin ~ metric, value.var = "higher_area_fraction")
setnames(higher, c("magnitude", "distribution"), c("magnitude_higher_area_fraction", "distribution_higher_area_fraction"))
reference <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "high_agreement_ma_basins_area.rds")))
reference[, ma_basin := as.character(ma_basin)]
check <- merge(higher, reference[, .(ma_basin, rel_da_higher, dist_da_higher)], by = "ma_basin", all = TRUE)
stopifnot(nrow(check) == nrow(basins),
  all(abs(check$magnitude_higher_area_fraction - check$rel_da_higher) < 1e-10),
  all(abs(check$distribution_higher_area_fraction - check$dist_da_higher) < 1e-10))
areas <- merge(areas, basins[, .(ma_basin, basin_name, group_code, grouped_rank, basin_plot)], by = "ma_basin", all.x = TRUE)
areas[, agreement_class := factor(agreement_class, levels = agreement_levels)]
agreement_colors <- c(color_agreement, Unavailable = "gray70")

# Three aligned bar panels, using the existing Figure 6 style -----------------
bar_theme <- theme_fig5 + theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
  panel.spacing.x = grid::unit(2.5, "mm"),
  plot.title = element_text(face = "bold", size = 11 * manuscript_font_scale),
  strip.text.x = element_text(face = "bold", size = 8 * manuscript_font_scale),
  axis.text.x = element_blank(), axis.ticks.x = element_blank(),
  legend.position = "right", legend.title = element_text(size = 9 * manuscript_font_scale),
  legend.text = element_text(size = 9 * manuscript_font_scale))
panels <- list()
for (i in seq_along(metric_columns)) {
  metric_name <- names(metric_columns)[i]
  p <- ggplot(areas[metric == metric_name], aes(basin_plot, 100 * area_fraction, fill = agreement_class)) +
    geom_col(width = .8, position = position_stack(reverse = TRUE)) +
    scale_fill_manual(values = agreement_colors, limits = agreement_levels, drop = FALSE,
      name = "Agreement") +
    labs(x = NULL, y = "Area fraction (%)", title = panel_titles[i]) + bar_theme
  if (i == 2) p <- p + theme(legend.position = "none", strip.text.x = element_blank(), strip.background.x = element_blank())
  panels[[i]] <- p
}
count_levels <- c(retained_count_levels[3:6], "NA")
count_colors <- c(retained_count_colours[3:6], "NA" = "gray70")
basins[, retained_count_group := as.character(cut(N_retained,
  c(-Inf, 0, 1, 3, 5, 7, Inf), labels = retained_count_levels))]
basins[!is.finite(proportion_joint), retained_count_group := "NA"]
basins[, `:=`(retained_count_group = factor(retained_count_group, levels = count_levels),
  consistency_pct = fifelse(is.finite(proportion_joint), 100 * proportion_joint, 100))]
panels[[3]] <- ggplot(basins, aes(basin_plot, consistency_pct, fill = retained_count_group)) +
  geom_col(width = .8) +
  geom_point(data = basins[is.finite(proportion_joint) & proportion_joint == 0],
    aes(y = 0), shape = 22, fill = "white", colour = "gray30", size = 1.6, stroke = .2) +
  scale_fill_manual(values = count_colors, limits = count_levels, drop = FALSE,
    name = "Retained\nproducts (n)") +
  labs(x = NULL, y = "Consistent retained\npairs (%)", title = panel_titles[3]) + bar_theme +
  theme(strip.text.x = element_blank(), strip.background.x = element_blank(),
    axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1,
      size = 10 * manuscript_font_scale, colour = "gray15", margin = margin(t = 5)),
    axis.ticks.x = element_line(), plot.margin = margin(6, 6, 75, 6))
for (i in seq_along(panels)) {
  panels[[i]] <- panels[[i]] +
    geom_hline(yintercept = c(25, 50, 75), colour = "gray65", linetype = "dashed", linewidth = .25) +
    facet_grid(cols = vars(group_code), scales = "free_x", space = "free_x",
      labeller = labeller(group_code = basin_group_labels)) +
    scale_x_discrete(labels = basin_labels, drop = TRUE) +
    scale_y_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(.025, .02))) +
    coord_cartesian(ylim = c(0, 100))
  built <- ggplot_build(panels[[i]])
  for (j in seq_len(nrow(built$layout$layout))) {
    code <- as.character(built$layout$layout$group_code[j])
    index <- built$layout$layout$SCALE_X[j]
    stopifnot(identical(as.character(built$layout$panel_scales_x[[index]]$get_limits()),
      basins[as.character(group_code) == code, ma_basin]))
  }
}
aligned <- align_plots(plotlist = panels, align = "v", axis = "lr")
figure <- plot_grid(plotlist = aligned, ncol = 1, rel_heights = c(1, .9, 1.9))

# Export the figure and plotted data -----------------------------------------
dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
summary <- merge(basins, higher, by = "ma_basin", all.x = TRUE)
setorder(summary, grouped_rank)
fwrite(summary, file.path(output_folder, "basin_agreement_consistency_summary.csv"))
fwrite(areas, file.path(output_folder, "original_agreement_area_fractions.csv"))
ggsave(file.path(output_folder, "basin_agreement_consistency.png"), figure,
  width = 50, height = 36, units = "cm", dpi = 220, bg = "white")
ggsave(file.path(output_folder, "basin_agreement_consistency.pdf"), figure,
  width = 50, height = 36, units = "cm", device = cairo_pdf, bg = "white")
message("Saved original agreement and post-filter consistency, preserving the Figure 6 order: ", output_folder)
