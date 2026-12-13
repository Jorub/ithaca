# Figure 5 SI 01: full versus filtered pairwise differences ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
# Both panels take the median across per-pair summaries from analysis stage 18.

summary <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_filtering_change_summary.rds"))
basins <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
basins$BasinID <- as.character(basins$BasinID)
map <- merge(basins, summary, by.x = "BasinID", by.y = "ma_basin", all.x = TRUE)
# Map panels ----
map_titles <- c(grid_change_pp = "a  Median grid-cell differences",
                aggregated_change_pp = "b  Basin-aggregated differences")
plots <- list()
for (metric in names(map_titles)) {
  title <- map_titles[[metric]]
  labels <- c("Decrease >=10 pp", "Decrease 5-10 pp", "Within +/-5 pp",
               "Increase 5-10 pp", "Increase >10 pp", "One retained product", "Unavailable")
  legend_labels <- labels
  if (!any(c(summary$grid_change_pp, summary$aggregated_change_pp) > 5, na.rm = TRUE)) {
    legend_labels <- labels[!startsWith(labels, "Increase")]
  }
  map$class <- as.character(cut(map[[metric]], c(-Inf, -10, -5, 5, 10, Inf),
                                labels = labels[1:5], include.lowest = TRUE))
  map$class[is.na(map$class)] <- "Unavailable"
  map$class[!is.na(map$N_retained) & map$N_retained == 1] <- "One retained product"
  map$class <- factor(map$class, levels = labels)
  colours <- setNames(c("#2166AC", "#67A9CF", "#FFF2B3", "#EF8A62", "#B2182B",
                         "gray35", "gray70"), labels)
  plots[[metric]] <- ggplot() +
    geom_sf(data = world_no_antarctica, fill = "gray95", colour = "gray80", linewidth = .04) +
    geom_sf(data = map, aes(fill = class), colour = "gray45", linewidth = .04) +
    scale_fill_manual(values = colours, limits = labels, breaks = legend_labels, drop = FALSE,
      name = "Filtering change\nRelative difference (pp)",
      guide = guide_legend(nrow = 3, byrow = TRUE)) +
    scale_y_continuous(breaks = seq(-60, 60, 30)) +
    coord_sf(ylim = c(-70, 90), expand = FALSE) +
    labs(x = NULL, y = NULL, title = title) + theme_map_fig5 +
    theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
}
local <- plots$grid_change_pp
aggregate <- plots$aggregated_change_pp
legend <- bottom_legend(local)
body <- ggarrange(local + theme(legend.position = "none"),
                   aggregate + theme(legend.position = "none"), ncol = 2, align = "hv")
figure <- cowplot::plot_grid(body, cowplot::ggdraw(legend), ncol = 1, rel_heights = c(1, .2))
save_manuscript_figure(figure, file.path(paths$si, "fig5_SI_01_filtering_change"),
                       c(figure_widths, 15))
