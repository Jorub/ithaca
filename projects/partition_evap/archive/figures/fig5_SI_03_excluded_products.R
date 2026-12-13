# Figure 5 SI 03: direction of excluded product deviations ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
# Prepared excluded-product counts and proportions ---------------------------
summary <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_product_retention_counts.rds"))
order <- summary[order(is.na(N_retained), -N_retained, as.integer(ma_basin)), ma_basin]
summary[, basin_plot := factor(ma_basin, levels = rev(order))]
basin_labels <- setNames(paste0(summary$basin_name, " (", summary$ma_basin, ")"), summary$ma_basin)
# The denominator contains excluded products only. A bar spans 100 percentage
# points: the negative share below zero and the positive share above zero.
bars <- melt(summary, id.vars = c("ma_basin", "basin_plot"), measure.vars = c("share_below", "share_above"),
  variable.name = "direction", value.name = "share")
bars[, direction := factor(direction, levels = c("share_below", "share_above"),
  labels = c("Below -10%", "Above +10%"))]
fig_excluded <- ggplot(bars[is.finite(share)], aes(basin_plot, share, fill = direction)) +
  geom_col(width = .8) + geom_hline(yintercept = 0, colour = "gray25", linewidth = .3) +
  geom_text(data = summary[N_excluded == 0], aes(basin_plot, 0, label = "0"),
             inherit.aes = FALSE, colour = "gray45", size = 2.5 * manuscript_font_scale) +
  scale_fill_manual(values = c("Below -10%" = fig5_col_low, "Above +10%" = fig5_col_high),
                     drop = FALSE, name = NULL) +
  scale_x_discrete(labels = basin_labels, drop = FALSE) +
  scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, .25),
    labels = function(x) scales::percent(abs(x), accuracy = 1)) +
  # Horizontal bars keep all basin names legible on a portrait SI page.
  coord_flip() +
  labs(x = NULL, y = "Share of excluded products",
       title = "Direction of water-balance deviations\namong excluded products") +
  theme_fig5 + theme(legend.position = "bottom", panel.grid.major.x = element_blank(),
                     axis.text.y = element_text(size = 8.5 * manuscript_font_scale))
save_manuscript_figure(fig_excluded, file.path(paths$si, "fig5_SI_03_excluded_products"),
                       c(figure_widths / 2, 26))
