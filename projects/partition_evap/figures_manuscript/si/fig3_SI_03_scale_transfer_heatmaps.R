# Figure 3 SI 03: fine-to-coarse agreement heatmaps ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
share_cols <- c(
  "0%" = "gray95",
  ">0-10%" = "#DEEBF7",
  "10-20%" = "#C6DBEF",
  "20-40%" = "#9ECAE1",
  "40-60%" = "#6BAED6",
  "60-80%" = "#3182BD",
  "80-100%" = "#08519C"
)

heatmap <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "scale_transfer_heatmap.rds"))
heatmap_data <- heatmap$data
magnitude_bin_levels <- heatmap$magnitude_bins
distribution_bin_levels <- heatmap$distribution_bins
fraction_levels <- heatmap$fraction_levels
share_levels <- heatmap$share_levels

# Four heatmaps at 8 degrees --------------------------------------------------
heatmap_theme <- theme_scale + theme(
  panel.grid = element_blank(),
  axis.text.x = element_text(angle = 45, hjust = 1),
  plot.title = element_text(size = 11 * manuscript_font_scale, face = "bold"),
  legend.position = "bottom"
)

heatmap_fill <- scale_fill_manual(
  values = share_cols,
  limits = share_levels, breaks = share_levels, drop = FALSE,
  na.value = "grey85",
  na.translate = FALSE,
  name = "Share of coarse cells within aggregated bin",
  guide = guide_legend(nrow = 1, title.position = "top")
)

heatmap_magnitude_higher <- ggplot(
  heatmap_data[metric == "Magnitude" & agreement_group == "Higher"],
  aes(x = coarse_bin, y = fraction_bin, fill = share_bin)
) +
  geom_tile(colour = "white", linewidth = 0.3, show.legend = TRUE) +
  scale_x_discrete(limits = magnitude_bin_levels, drop = FALSE) +
  scale_y_discrete(limits = fraction_levels, drop = FALSE) +
  heatmap_fill +
  labs(
    title = "a  Higher magnitude agreement",
    x = "Aggregated sIQR at 8°",
    y = "Area fraction of 0.25° cells\nwith higher agreement"
  ) +
  heatmap_theme

heatmap_magnitude_lower <- ggplot(
  heatmap_data[metric == "Magnitude" & agreement_group == "Lower"],
  aes(x = coarse_bin, y = fraction_bin, fill = share_bin)
) +
  geom_tile(colour = "white", linewidth = 0.3, show.legend = TRUE) +
  scale_x_discrete(limits = magnitude_bin_levels, drop = FALSE) +
  scale_y_discrete(limits = fraction_levels, drop = FALSE) +
  heatmap_fill +
  labs(
    title = "b  Lower magnitude agreement",
    x = "Aggregated sIQR at 8°",
    y = "Area fraction of 0.25° cells\nwith lower agreement"
  ) +
  heatmap_theme

heatmap_distribution_higher <- ggplot(
  heatmap_data[metric == "Distribution" & agreement_group == "Higher"],
  aes(x = coarse_bin, y = fraction_bin, fill = share_bin)
) +
  geom_tile(colour = "white", linewidth = 0.3, show.legend = TRUE) +
  scale_x_discrete(limits = distribution_bin_levels, drop = FALSE) +
  scale_y_discrete(limits = fraction_levels, drop = FALSE) +
  heatmap_fill +
  labs(
    title = "c  Higher distribution agreement",
    x = "Aggregated distribution match ratio at 8°",
    y = "Area fraction of 0.25° cells\nwith higher agreement"
  ) +
  heatmap_theme

heatmap_distribution_lower <- ggplot(
  heatmap_data[metric == "Distribution" & agreement_group == "Lower"],
  aes(x = coarse_bin, y = fraction_bin, fill = share_bin)
) +
  geom_tile(colour = "white", linewidth = 0.3, show.legend = TRUE) +
  scale_x_discrete(limits = distribution_bin_levels, drop = FALSE) +
  scale_y_discrete(limits = fraction_levels, drop = FALSE) +
  heatmap_fill +
  labs(
    title = "d  Lower distribution agreement",
    x = "Aggregated distribution match ratio at 8°",
    y = "Area fraction of 0.25° cells\nwith lower agreement"
  ) +
  heatmap_theme

# Extract the shared legend from panel c and display every share category.
legend_table <- ggplotGrob(
  heatmap_distribution_higher + theme(legend.position = "bottom")
)
legend_index <- which(legend_table$layout$name == "guide-box-bottom")
if (length(legend_index) == 0) {
  legend_index <- which(legend_table$layout$name == "guide-box")
}
stopifnot(length(legend_index) == 1)
common_heatmap_legend <- legend_table$grobs[[legend_index]]
stopifnot(inherits(common_heatmap_legend, "gtable"))

fig_scale_transfer <- ggarrange(
  heatmap_magnitude_higher, heatmap_magnitude_lower,
  heatmap_distribution_higher, heatmap_distribution_lower,
  nrow = 2, ncol = 2, align = "hv",
  legend = "none"
)
# Add the legend separately to avoid ggarrange's legend unit conversion.
fig_scale_transfer <- cowplot::plot_grid(
  fig_scale_transfer, cowplot::ggdraw(common_heatmap_legend),
  ncol = 1, rel_heights = c(1, 0.1)
)

save_manuscript_figure(fig_scale_transfer,
  file.path(paths$si, "fig3_SI_03_scale_transfer_heatmaps"), c(figure_widths, 23))
