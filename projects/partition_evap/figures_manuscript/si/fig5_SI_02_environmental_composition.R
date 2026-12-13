# Figure 5 SI 02: basin groups and environmental composition -------------------
library(data.table)
library(sf)
library(ggplot2)
library(ggrepel)
library(cowplot)
library(scales)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ---------------------------------------------------------------
paths <- manuscript_paths()
input_file <- file.path(PATH_SAVE_PARTITION_EVAP, "basin_environmental_composition.rds")
basin_file <- file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds")
figure_width_cm <- 56
figure_height_cm <- 60
basin_name_size <- 16
basin_name_angle <- 60
environment_order <- c("Land cover", "Biome", "Climate (Beck v2)", "Elevation", "ET quantile")
panel_heights <- c(3.0, 1.3, 1.9, 1.6, 1.2, 2.0)
output_stem <- "fig5_SI_02_environmental_composition"
group_strip_labels <- basin_group_labels

# Fresh environmental fractions and manually reviewed groups ------------------
inputs <- readRDS(input_file)
stopifnot(identical(inputs$climate_detail, "full"))
basins <- copy(as.data.table(inputs$basin_summary))
fractions <- copy(as.data.table(inputs$environmental_fractions))
class_levels <- inputs$class_levels
setorder(basins, grouped_rank)
basin_order <- basins$ma_basin
group_code_levels <- as.character(inputs$group_sizes$group_code)
basins[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
  group_code = factor(group_code, levels = group_code_levels))]
fractions[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
  group_code = factor(group_code, levels = group_code_levels))]
basin_labels <- setNames(paste0(basins$basin_name, " (", basins$ma_basin, ")"), basin_order)
palettes <- basin_environment_colours
biome_labels <- basin_biome_labels
for (environment in environment_order) {
  stopifnot(all(class_levels[[environment]] %in% names(palettes[[environment]])))
}

# a: Six environmental groups, rather than a map of consistency ----------------
ma_sf <- st_transform(readRDS(basin_file), 4326)
ma_sf$BasinID <- as.character(ma_sf$BasinID)
map_data <- merge(ma_sf[, c("BasinID", "Name")], basins,
  by.x = "BasinID", by.y = "ma_basin", all.x = TRUE)
map_data$environmental_group <- factor(map_data$group_code, levels = group_code_levels)
map_labels <- cbind(st_drop_geometry(map_data), st_coordinates(st_transform(
  st_point_on_surface(st_transform(map_data, 6933)), 4326)))
fig_map <- ggplot() +
  geom_sf(data = world_no_antarctica, fill = "gray95", colour = "gray80", linewidth = .04) +
  geom_sf(data = map_data, aes(fill = environmental_group), colour = "gray15", linewidth = .04) +
  geom_label_repel(data = map_labels, aes(X, Y, label = BasinID), seed = 42,
    size = 3.2 * manuscript_font_scale, min.segment.length = 0, max.overlaps = Inf, box.padding = .35,
    point.padding = .05, colour = "gray25", fill = "white", label.size = .15,
    segment.colour = "gray40") +
  scale_fill_manual(values = basin_group_colours, limits = group_code_levels,
    labels = unname(basin_group_labels[group_code_levels]), drop = FALSE,
    name = "Environmental group",
    guide = guide_legend(ncol = 1, byrow = TRUE, title.position = "top")) +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = FALSE) +
  labs(x = NULL, y = NULL, title = "a  Environmental basin groups") +
  # Match Figure 5a's theme_map_fig5: boxed panel, grid, axes and ticks.
  theme_bw(base_size = 16 * manuscript_font_scale) + theme(
    panel.background = element_rect(fill = NA), panel.ontop = TRUE,
    panel.border = element_rect(fill = NA, colour = "gray20", linewidth = .5),
    panel.grid.major = element_line(colour = "gray70", linewidth = .2),
    panel.grid.minor = element_blank(),
    axis.text = element_text(colour = "gray40", size = 14 * manuscript_font_scale),
    axis.ticks = element_line(colour = "gray55", linewidth = .25),
    axis.ticks.length = grid::unit(.12, "cm"),
    legend.position = "left", legend.text = element_text(size = 14 * manuscript_font_scale),
    legend.title = element_text(size = 16 * manuscript_font_scale), legend.key.width = grid::unit(8, "mm"),
    legend.key.height = grid::unit(14, "mm"), legend.spacing.y = grid::unit(2, "mm"),
    plot.title = element_text(face = "bold", size = 20 * manuscript_font_scale),
    plot.margin = margin(6, 8, 6, 8))

# b-f: Environmental composition; no consistency barplot ---------------------
bar_theme <- theme_bw(base_size = 16 * manuscript_font_scale) + theme(
  axis.text = element_text(size = 14 * manuscript_font_scale), axis.title = element_text(size = 16 * manuscript_font_scale),
  panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
  panel.grid.major.y = element_line(colour = "gray88", linewidth = .25),
  plot.title = element_text(face = "bold", size = 20 * manuscript_font_scale),
  legend.title = element_text(size = 16 * manuscript_font_scale), legend.text = element_text(size = 14 * manuscript_font_scale),
  legend.key.height = grid::unit(5, "mm"), panel.spacing.x = grid::unit(2.5, "mm"),
  strip.text.x = element_text(size = 14 * manuscript_font_scale, face = "bold", margin = margin(4, 0, 4, 0)),
  strip.background = element_rect(fill = "gray94", colour = "gray60"),
  plot.margin = margin(5, 6, 5, 6))
environment_plots <- list()
for (i in seq_along(environment_order)) {
  environment <- environment_order[i]
  environment_title <- if (environment == "Climate (Beck v2)") {
    "K\u00f6ppen-Geiger classes"
  } else environment
  data <- copy(fractions[environmental_category == environment])
  data[, environmental_class := factor(environmental_class, levels = class_levels[[environment]])]
  class_labels <- if (environment == "Biome") {
    unname(biome_labels[class_levels[[environment]]])
  } else if (environment == "ET quantile") {
    c("0-20%", "20-40%", "40-60%", "60-80%", "80-100%")
  } else class_levels[[environment]]
  legend_title <- switch(environment, "Elevation" = "Elevation (m)",
    "ET quantile" = "Global ET quantile", environment_title)
  environment_plots[[environment]] <- ggplot(data,
    aes(basin_plot, area_fraction, fill = environmental_class)) +
    geom_col(width = .85) +
    facet_grid(cols = vars(group_code), scales = "free_x", space = "free_x",
      labeller = labeller(group_code = group_strip_labels)) +
    scale_x_discrete(labels = basin_labels, drop = TRUE) +
    scale_y_continuous(breaks = c(0, .5, 1), labels = label_percent(),
      expand = expansion(mult = c(0, .02))) +
    coord_cartesian(ylim = c(0, 1)) +
    scale_fill_manual(values = palettes[[environment]], breaks = class_levels[[environment]],
      labels = class_labels, drop = FALSE, name = legend_title) +
    labs(x = NULL, y = "Area fraction", title = paste0(letters[i + 1L], "  ", environment_title)) +
    bar_theme + theme(strip.text.x = element_blank(), strip.background.x = element_blank(),
      axis.text.x = element_blank(), axis.ticks.x = element_blank())
  if (i == 1) environment_plots[[environment]] <- environment_plots[[environment]] +
    theme(strip.text.x = element_text(size = 14 * manuscript_font_scale, face = "bold"),
      strip.background.x = element_rect(fill = "gray94", colour = "gray60"))
  if (environment == "Land cover") environment_plots[[environment]] <-
    environment_plots[[environment]] + guides(fill = guide_legend(ncol = 2))
  if (environment == "Climate (Beck v2)") {
    environment_plots[[environment]] <- environment_plots[[environment]] +
      guides(fill = guide_legend(ncol = 3, byrow = FALSE)) +
      theme(legend.key.height = grid::unit(4.5, "mm"), legend.text = element_text(size = 14 * manuscript_font_scale))
  }
  if (i == length(environment_order)) {
    environment_plots[[environment]] <- environment_plots[[environment]] + theme(
      axis.text.x = element_text(size = basin_name_size * manuscript_font_scale, angle = basin_name_angle,
        hjust = 1, vjust = 1, colour = "black", margin = margin(t = 8)),
      axis.ticks.x = element_line())
  }
}

# Preserve the identical basin order and panel widths across all bar rows.
bar_panels <- environment_plots
for (panel in bar_panels) {
  built <- ggplot_build(panel)
  for (i in seq_len(nrow(built$layout$layout))) {
    code <- as.character(built$layout$layout$group_code[i])
    scale_index <- built$layout$layout$SCALE_X[i]
    displayed_order <- built$layout$panel_scales_x[[scale_index]]$get_limits()
    stopifnot(identical(as.character(displayed_order),
      basins[as.character(group_code) == code, ma_basin]))
  }
}
aligned <- align_plots(plotlist = bar_panels, align = "v", axis = "lr")
body <- plot_grid(plotlist = aligned, ncol = 1, rel_heights = panel_heights[-1])
figure <- plot_grid(fig_map, body, ncol = 1,
  rel_heights = c(panel_heights[1], sum(panel_heights[-1])))

# Export ---------------------------------------------------------------------
save_manuscript_figure(figure, file.path(paths$si, output_stem),
  c(figure_width_cm, figure_height_cm))
ggsave(file.path(paths$si, paste0(output_stem, "_preview.png")), figure,
  width = figure_width_cm, height = figure_height_cm, units = "cm", dpi = 100, bg = "white")
