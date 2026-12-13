# Figure 5 SI 04: frequency of exception pairs ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
# Prepared retained-pair exception frequencies --------------------------------
basins <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
basins$BasinID <- as.character(basins$BasinID)
summary <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_compensating_pair_counts.rds"))
map <- merge(basins, summary, by.x = "BasinID", by.y = "ma_basin", all.x = TRUE)
labels <- c("0%", ">0-20%", ">20-40%", ">40-60%", ">60-80%", ">80-100%", "Not assessable")
map$class <- as.character(cut(map$proportion, c(-Inf, 0, .2, .4, .6, .8, 1),
                               labels = labels[1:6]))
map$class[is.na(map$class)] <- "Not assessable"
map$class <- factor(map$class, levels = labels)
colours <- setNames(c("gray95", "#EFEDF5", "#DADAEB", "#BCBDDC", "#9E9AC8", "#6A51A3", "gray70"), labels)
figure <- ggplot() +
  geom_sf(data = world_no_antarctica, fill = "gray95", colour = "gray80", linewidth = .04) +
  geom_sf(data = map, aes(fill = class), colour = "gray45", linewidth = .04) +
  scale_fill_manual(values = colours, limits = labels, drop = FALSE,
    name = "Retained pairs with\nlarge gap and compensation", guide = guide_legend(nrow = 2)) +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = FALSE) + labs(x = NULL, y = NULL) +
  theme_map_fig5 + theme(legend.position = "bottom")
save_manuscript_figure(figure, file.path(paths$si, "fig5_SI_04_compensating_pairs"),
                       c(figure_widths, 16))
