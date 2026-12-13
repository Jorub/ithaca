# Figure 6: basin-grid consistency after water-balance filtering ---------------
library(data.table)
library(sf)
library(ggplot2)
library(ggrepel)
library(cowplot)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ---------------------------------------------------------------
paths <- manuscript_paths()
input_file <- file.path(PATH_SAVE_PARTITION_EVAP, "basin_environmental_composition.rds")
figure_height_cm <- 40

# Fresh analysis outputs; grouping and proportions are not fitted in this plot -
inputs <- readRDS(input_file)
basin_summary <- copy(as.data.table(inputs$basin_summary))
settings <- attr(basin_summary, "criteria")
stopifnot(!is.null(settings), all(c("proportion_joint", "proportion_gap", "proportion_area_20") %in% names(basin_summary)))
setorder(basin_summary, grouped_rank)
basin_order <- basin_summary$ma_basin
group_code_levels <- as.character(inputs$group_sizes$group_code)
basin_summary[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
  group_code = factor(group_code, levels = group_code_levels),
  retained_count_group = cut(N_retained, c(-Inf, 0, 1, 3, 5, 7, Inf), labels = retained_count_levels))]
basin_labels <- setNames(paste0(basin_summary$basin_name, " (", basin_summary$ma_basin, ")"), basin_order)

# a: Geography of joint consistency ------------------------------------------
ma_sf <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
ma_sf$BasinID <- as.character(ma_sf$BasinID)
map_data <- merge(ma_sf[, c("BasinID", "Name")], basin_summary,
  by.x = "BasinID", by.y = "ma_basin", all.x = TRUE)
map_data$joint_class <- as.character(cut(map_data$proportion_joint,
  c(-Inf, 0, .25, .5, .75, 1), labels = basin_consistency_levels[1:5]))
map_data$joint_class[is.na(map_data$joint_class)] <- "NA"
map_data$joint_class <- factor(map_data$joint_class, levels = basin_consistency_levels)
map_labels <- cbind(st_drop_geometry(map_data), st_coordinates(st_transform(
  st_point_on_surface(st_transform(map_data, 6933)), 4326)))
fig_map <- ggplot() +
  geom_sf(data = world_no_antarctica, fill = "gray95", colour = "gray80", linewidth = .04) +
  geom_sf(data = map_data, aes(fill = joint_class), colour = "gray45", linewidth = .04) +
  geom_label_repel(data = map_labels, aes(X, Y, label = BasinID), seed = 42,
    min.segment.length = 0, box.padding = .35, point.padding = .05, size = 2 * manuscript_font_scale,
    colour = "gray25", fill = "white", segment.colour = "gray35", max.overlaps = Inf) +
  scale_fill_manual(values = basin_consistency_colours, limits = basin_consistency_levels,
    drop = FALSE, name = "Basin-grid consistency\nbetween products",
    guide = guide_legend(ncol = 1, title.position = "top")) +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = FALSE) +
  labs(x = NULL, y = NULL, title = "a") + theme_map_fig5 +
  theme(legend.position = "left")

# b-d: Same retained-pair denominator and basin order in all three panels ------
panel_metrics <- c("proportion_joint", "proportion_gap", "proportion_area_20")
panel_titles <- c("b  Basin-grid consistency between products",
  paste0("c  Absolute basin-grid gap <", settings$gap_threshold_pp, " pp"),
  paste0("d  Grid-cell differences >", 100 * settings$large_difference_threshold,
    "% over no more than ", 100 * settings$joint_area_limit, "% of area"))
bar_theme <- theme_fig5 + theme(
  panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
  panel.spacing.x = grid::unit(2.5, "mm"),
  plot.title = element_text(face = "bold", size = 11 * manuscript_font_scale),
  strip.text.x = element_text(face = "bold", size = 8 * manuscript_font_scale),
  axis.text.x = element_blank(), axis.ticks.x = element_blank(),
  legend.position = "right", legend.title = element_text(size = 9 * manuscript_font_scale),
  legend.text = element_text(size = 9 * manuscript_font_scale))
bar_panels <- list()
for (i in seq_along(panel_metrics)) {
  data <- copy(basin_summary)
  data[, value := get(panel_metrics[i])]
  p <- ggplot(data, aes(basin_plot)) + geom_blank(aes(y = 0)) +
    geom_col(data = data[!is.finite(value)], aes(y = 1), fill = "gray70", width = .8)
  if (i == 1) {
    p <- p + geom_col(data = data[is.finite(value)],
      aes(y = value, fill = retained_count_group), width = .8) +
      scale_fill_manual(values = retained_count_colours, limits = retained_count_levels[3:6],
        drop = FALSE, name = "Retained\nproducts (n)")
  } else {
    p <- p + geom_col(data = data[is.finite(value)], aes(y = value),
      fill = if (i == 2) "#4D648D" else "#D99543", width = .8)
  }
  if (i == 1) {
    p <- p + geom_point(data = data[is.finite(value) & value == 0],
      aes(y = 0, fill = retained_count_group), shape = 22, colour = "gray30",
      size = 1.6, stroke = .2, show.legend = FALSE)
  } else {
    p <- p + geom_point(data = data[is.finite(value) & value == 0], aes(y = 0),
      shape = 22, fill = "white", colour = "gray30", size = 1.6, stroke = .2)
  }
  p <- p + geom_hline(yintercept = c(.25, .5, .75), colour = "gray65", linetype = "dashed", linewidth = .25) +
    facet_grid(cols = vars(group_code), scales = "free_x", space = "free_x",
      labeller = labeller(group_code = basin_group_labels)) +
    scale_x_discrete(labels = basin_labels, drop = TRUE) +
    scale_y_continuous(breaks = seq(0, 1, .25), labels = scales::label_percent(accuracy = 1),
      expand = expansion(mult = c(.025, .02))) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(x = NULL, y = "Proportion of\nretained pairs", title = panel_titles[i]) + bar_theme
  if (i > 1) p <- p + theme(strip.text.x = element_blank(), strip.background.x = element_blank())
  if (i == length(panel_metrics)) p <- p + theme(
    axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1,
      size = 7 * manuscript_font_scale, margin = margin(t = 3)),
    axis.ticks.x = element_line(), plot.margin = margin(5.5, 8, 18, 5.5))
  bar_panels[[i]] <- p
  built <- ggplot_build(p)
  for (j in seq_len(nrow(built$layout$layout))) {
    code <- as.character(built$layout$layout$group_code[j])
    scale_index <- built$layout$layout$SCALE_X[j]
    stopifnot(identical(as.character(built$layout$panel_scales_x[[scale_index]]$get_limits()),
      basin_summary[as.character(group_code) == code, ma_basin]))
  }
}
aligned <- align_plots(plotlist = bar_panels, align = "v", axis = "lr")
body <- plot_grid(plotlist = aligned, ncol = 1, rel_heights = c(1.05, .8, 1.2))
fig_overview <- plot_grid(fig_map, body, ncol = 1, rel_heights = c(1.55, 3.05))

# Export ---------------------------------------------------------------------
save_manuscript_figure(fig_overview,
  file.path(paths$main, "fig6_retained_pair_consistency"), c(figure_widths, figure_height_cm))
ggsave(file.path(paths$main, "fig6_retained_pair_consistency_preview.png"), fig_overview,
  width = figure_widths, height = figure_height_cm, units = "cm", dpi = 120, bg = "white")
