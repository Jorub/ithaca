# Continuous centred-ET match ratios and their change ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
output_folder <- file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "exploratory", "centering")
figure_size <- c(figure_widths, 18)

# Existing match ratios and precomputed changes; no tests are repeated ----
comparison <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                               "centering_comparison.rds")))
thresholds <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                "thresholds_distribution_agreement.RDS"))
high_cutoff <- unname(thresholds[5])
stopifnot(!anyDuplicated(comparison[, .(lon, lat)]),
          all(is.finite(comparison$index.x)),
          all(comparison$index.x >= 0 & comparison$index.x <= 1),
          all(comparison$index_diff >= 0 & comparison$index_diff <= 1),
          isTRUE(all.equal(comparison$index_diff, comparison$index.x - comparison$index.y)),
          high_cutoff > 0 & high_cutoff < 1)
comparison[, `:=`(match_ratio_pct = 100 * index.x,
                  improvement_pp = 100 * index_diff)]

map_theme <- theme_map_leg + theme(
  plot.title = element_text(size = 13 * manuscript_font_scale, face = "bold"),
  legend.title = element_text(size = 11 * manuscript_font_scale),
  legend.text = element_text(size = 10 * manuscript_font_scale),
  plot.margin = margin(8, 12, 8, 8)
)
colour_guide <- guide_colourbar(barheight = unit(6, "cm"), barwidth = unit(.5, "cm"),
                                ticks = TRUE, frame.colour = "gray50")

# Continuous ratios, with a colour change at the original High cutoff ----
ratio_map <- ggplot(comparison) +
  geom_tile(aes(lon, lat, fill = match_ratio_pct), width = .25, height = .25) +
  geom_sf(data = world_no_antarctica, fill = NA, colour = "gray40", linewidth = .25) +
  scale_fill_gradientn(
    colours = c("#D55E00", "#FEE8C8", "#DEEBF7", "#08519C"),
    values = c(0, high_cutoff, high_cutoff + 1e-6, 1), limits = c(0, 100),
    breaks = c(0, 20, 100 * high_cutoff, 60, 80, 100),
    labels = c("0", "20", sprintf("%.2f\nHigh cutoff", 100 * high_cutoff), "60", "80", "100"),
    name = "Match ratio (%)", guide = colour_guide
  ) +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(xlim = c(-180, 180), ylim = c(-70, 90), expand = FALSE) +
  labs(x = NULL, y = NULL, title = "a  Distribution match ratio after centring ET") +
  map_theme

# Change is already calculated in the analysis; display in percentage points ----
improvement_map <- ggplot(comparison) +
  geom_tile(aes(lon, lat, fill = improvement_pp), width = .25, height = .25) +
  geom_sf(data = world_no_antarctica, fill = NA, colour = "gray40", linewidth = .25) +
  scale_fill_gradientn(
    colours = c("#F7FCF5", "#C7E9C0", "#74C476", "#238B45", "#00441B"),
    limits = c(0, 100), breaks = seq(0, 100, 20),
    name = "Match-ratio increase\n(percentage points)", guide = colour_guide
  ) +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(xlim = c(-180, 180), ylim = c(-70, 90), expand = FALSE) +
  labs(x = NULL, y = NULL, title = "b  Change in match ratio after centring ET") +
  map_theme

save_manuscript_figure(ratio_map, file.path(output_folder, "centered_distribution_match_ratios"), figure_size)
save_manuscript_figure(improvement_map, file.path(output_folder, "centering_match_ratio_improvement"), figure_size)
maps <- ggarrange(ratio_map, improvement_map, ncol = 1, align = "v")
save_manuscript_figure(maps, file.path(output_folder, "centering_match_ratio_maps"), c(figure_widths, 34))
