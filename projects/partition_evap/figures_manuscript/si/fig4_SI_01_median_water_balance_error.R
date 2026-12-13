# Figure 4 SI 01: ensemble-median water-balance map ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
wb_levels <- c("Below -10%", "Within 10%", "Above +10%")
wb_cols <- c("Below -10%" = fig5_col_low, "Within 10%" = "#4DAF4A",
             "Above +10%" = fig5_col_high)

# Prepared accuracy summaries -------------------------------------------------
accuracy <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_accuracy_summary.rds"))
basin_summary <- accuracy$basins
ma_sf <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))

# Panel a: ensemble-median error with 10% tolerance ----
ma_sf$BasinID <- as.character(ma_sf$BasinID)
map_data <- merge(
  ma_sf[, c("BasinID", "Name")], basin_summary,
  by.x = "BasinID", by.y = "ma_basin", all.x = TRUE
)

fig_map_5a <- ggplot() +
  geom_sf(data = world_no_antarctica,
          fill = "gray95", color = "gray80", linewidth = .04) +
  geom_sf(data = map_data, aes(fill = median_wb_class),
          color = "gray35", linewidth = .04) +
  geom_label_repel(
    data = map_data,
    aes(label = BasinID, geometry = geometry),
    stat = "sf_coordinates", min.segment.length = 0,
    box.padding = 0.5, point.padding = 0.1,
    size = 2 * manuscript_font_scale, segment.color = "gray35", max.overlaps = Inf
  ) +
  scale_fill_manual(values = wb_cols, limits = wb_levels, drop = FALSE,
                    na.value = "gray85", na.translate = FALSE,
                    name = "Ensemble-median error") +
  labs(x = NULL, y = NULL, title = "a") +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = FALSE) +
  theme_map_fig5 +
  theme(legend.position = "none")
fig_map <- fig_map_5a + labs(title = NULL) + theme(legend.position = "bottom")
save_manuscript_figure(fig_map,
  file.path(paths$si, "fig4_SI_01_median_water_balance_error"), c(figure_widths, 16))
