# Supplementary Figure 6: change in grid-cell differences after filtering ----
library(data.table)
library(sf)

source("source/partition_evap.R")
source("source/partition_evap_graphics.R")

# Data ----
# Run figure6_basin_filtering.R first to save the basin summary.
basin_summary <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "basin_filtering_summary.rds"
)))
ma_sf <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
basin_summary[, ma_basin := as.character(ma_basin)]
ma_sf$BasinID <- as.character(ma_sf$BasinID)
stopifnot(!anyDuplicated(basin_summary[, .(ma_basin)]))

map_data <- merge(
  ma_sf[, c("BasinID", "Name")], basin_summary,
  by.x = "BasinID", by.y = "ma_basin", all.x = TRUE
)

# Map ----
# delta_D = D_retained - D_full, calculated on common valid grid cells.
# Preserve the existing thresholds; describe them in the SI caption.
change_breaks <- c(-Inf, -0.1, -0.05, 0.05, 0.1, Inf)
change_labels <- c("Strong reduction", "Reduction", "Little change",
                   "Increase", "Strong increase")
map_data$filtering_change <- cut(
  map_data$delta_D, breaks = change_breaks, labels = change_labels,
  include.lowest = TRUE
)

fig_filtering_change <- ggplot() +
  geom_sf(data = world_no_antarctica,
          fill = "gray95", colour = "gray80", linewidth = 0.2) +
  geom_sf(data = map_data, aes(fill = filtering_change),
          colour = "gray45", linewidth = 0.25) +
  scale_fill_manual(
    values = setNames(colorRampPalette(c(fig5_col_low, fig5_col_mid,
                                         fig5_col_high))(5), change_labels),
    limits = change_labels, drop = FALSE,
    name = "Filtering effect\nGrid-cell differences", na.value = "gray85",
    guide = guide_legend(nrow = 2, byrow = TRUE)
  ) +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_map_fig5 +
  theme(legend.position = "bottom")

# Save ----
ggsave(
  filename = paste0(PATH_SAVE_PARTITION_EVAP_FIGURES,
                    "supplement/fig6_SI_filtering_change.pdf"),
  plot = fig_filtering_change, width = figure_widths / 2, height = 11,
  units = "cm", dpi = 300, device = cairo_pdf, bg = "white"
)
ggsave(
  filename = paste0(PATH_SAVE_PARTITION_EVAP_FIGURES,
                    "supplement/fig6_SI_filtering_change.png"),
  plot = fig_filtering_change, width = figure_widths / 2, height = 11,
  units = "cm", dpi = 300, bg = "white"
)
