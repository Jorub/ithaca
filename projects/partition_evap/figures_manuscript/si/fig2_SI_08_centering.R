# Figure 2 SI 08: centred distributions, maps and supporting summaries ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
figure_height <- 43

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
  axis.text = element_text(size = 18 * manuscript_font_scale),
  plot.title = element_text(size = 20 * manuscript_font_scale, face = "bold"),
  legend.title = element_text(size = 18 * manuscript_font_scale),
  legend.text = element_text(size = 18 * manuscript_font_scale),
  plot.margin = margin(8, 12, 8, 8)
)
colour_guide <- guide_colourbar(barheight = unit(8, "cm"), barwidth = unit(.5, "cm"),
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

# Supporting histogram and comparison of continuous ratios ----
summary_theme <- theme_fig5 + theme(
  plot.title = element_text(size = 20 * manuscript_font_scale, face = "bold"),
  axis.title = element_text(size = 18 * manuscript_font_scale),
  axis.text = element_text(size = 18 * manuscript_font_scale),
  plot.margin = margin(8, 15, 8, 10)
)
improvement_distribution <- ggplot(comparison, aes(improvement_pp)) +
  geom_histogram(binwidth = 20, boundary = 0, fill = "#238B45", colour = "white") +
  scale_x_continuous(breaks = seq(0, 100, 20)) +
  labs(x = "Match-ratio increase\n(percentage points)", y = "Number of\ngrid cells",
       title = "c  Distribution of\nmatch-ratio increases") + summary_theme

match_ratios <- ggplot(comparison) +
  geom_boxplot(aes(x = 1, y = 100 * index.x), fill = "#DEEBF7") +
  geom_boxplot(aes(x = 2, y = 100 * index.y), fill = "gray90") +
  scale_x_continuous(breaks = c(1, 2), labels = c("Centred ET", "Uncentred ET")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = NULL, y = "Match ratio (%)", title = "d  Centred and uncentred ET") +
  summary_theme

summaries <- ggarrange(improvement_distribution, match_ratios, ncol = 2)
fig_distribution <- ggarrange(ratio_map, improvement_map, summaries,
                              ncol = 1, heights = c(1.7, 1.7, .9), align = "v")
save_manuscript_figure(fig_distribution, file.path(paths$si, "fig2_SI_08_centering"),
                       c(figure_widths, figure_height))
