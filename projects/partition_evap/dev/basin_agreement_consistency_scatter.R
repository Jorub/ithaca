# Higher/lower agreement versus retained-pair consistency ------------
library(data.table)
library(ggplot2)
library(ggrepel)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")

# Configuration ---------------------------------------------------------------
output_folder <- file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "exploratory/basin_agreement_consistency")
higher_classes <- c("High", "Above average")
lower_classes <- c("Low", "Below average")

# Read the same analysis inputs as the manuscript comparison -------------------
basins <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "retained_pair_consistency_summary.rds")))
basins[, ma_basin := as.character(ma_basin)]
groups <- fread("projects/partition_evap/figures_manuscript/basin_environment_groups.csv",
  colClasses = c(ma_basin = "character"))
basins <- merge(basins, groups[, .(ma_basin, group_code)], by = "ma_basin", all.x = TRUE)
areas <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_agreement_class_fractions.rds"))
dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
stopifnot(!anyDuplicated(basins$ma_basin))
comparison <- areas[, .(higher = sum(area_fraction[agreement_class %in% higher_classes]),
  lower = sum(area_fraction[agreement_class %in% lower_classes])), .(ma_basin, metric)]
comparison <- melt(comparison, id.vars = c("ma_basin", "metric"),
  measure.vars = c("higher", "lower"), variable.name = "agreement_band", value.name = "area_fraction")
comparison <- merge(comparison, basins[, .(ma_basin, basin_name, group_code, N_retained,
  N_assessable_pairs, proportion_joint)], by = "ma_basin", all.x = TRUE)
# Basins without an assessable retained pair have no consistency value.
scatter_data <- comparison[is.finite(proportion_joint) & N_assessable_pairs > 0]
scatter_data[, `:=`(area_fraction_pct = 100 * area_fraction,
  consistency_pct = 100 * proportion_joint,
  metric = factor(metric, levels = c("magnitude", "distribution"),
    labels = c("Magnitude agreement", "Distribution agreement")),
  agreement_band = factor(agreement_band, levels = c("higher", "lower"),
    labels = c("High + Above average", "Low + Below average")),
  group_code = factor(group_code, levels = names(basin_group_labels)))]
stopifnot(nrow(scatter_data) == 4L * nrow(basins[is.finite(proportion_joint) & N_assessable_pairs > 0]),
  all(scatter_data$area_fraction_pct >= -1e-10 & scatter_data$area_fraction_pct <= 100 + 1e-10))
# Remove only machine-scale rounding at the 0/100% plotting boundaries.
scatter_data[, area_fraction_pct := pmin(100, pmax(0, area_fraction_pct))]

fig_scatter <- ggplot(scatter_data, aes(area_fraction_pct, consistency_pct)) +
  geom_point(aes(colour = group_code), size = 2.8, alpha = .85) +
  geom_text_repel(aes(label = ma_basin), seed = 42, size = 2.7 * manuscript_font_scale,
    colour = "gray20", segment.colour = "gray60", segment.size = .2,
    min.segment.length = 0, box.padding = .25, point.padding = .2,
    max.overlaps = Inf, max.time = 2) +
  facet_grid(metric ~ agreement_band, switch = "y") +
  scale_colour_manual(values = basin_group_colours, breaks = names(basin_group_labels),
    labels = basin_group_labels, name = NULL, guide = guide_legend(ncol = 3, byrow = TRUE)) +
  scale_x_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(.055, .055))) +
  scale_y_continuous(breaks = seq(0, 100, 25), expand = expansion(mult = c(.06, .07))) +
  coord_cartesian(xlim = c(0, 100), ylim = c(0, 100), clip = "off") +
  labs(x = "Area fraction (%)", y = "Consistent retained pairs (%)") +
  theme_bw(base_size = 11 * manuscript_font_scale) +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "gray90", linewidth = .3),
    panel.spacing = grid::unit(10, "mm"), strip.background = element_rect(fill = "gray96", colour = NA),
    strip.text = element_text(face = "bold", size = 11 * manuscript_font_scale),
    strip.placement = "outside", axis.text = element_text(colour = "gray20"),
    legend.position = "bottom", legend.text = element_text(size = 9 * manuscript_font_scale),
    legend.margin = margin(t = 12), plot.margin = margin(12, 16, 10, 12))

ggsave(file.path(output_folder, "basin_agreement_consistency_scatter.png"), fig_scatter,
  width = 38, height = 31, units = "cm", dpi = 220, bg = "white")
ggsave(file.path(output_folder, "basin_agreement_consistency_scatter.pdf"), fig_scatter,
  width = 38, height = 31, units = "cm", device = cairo_pdf, bg = "white")
fwrite(scatter_data, file.path(output_folder, "basin_agreement_consistency_scatter_data.csv"))
message("Saved four scatter plots for ", uniqueN(scatter_data$ma_basin),
  " basins; ", nrow(basins[!is.finite(proportion_joint) | N_assessable_pairs == 0]),
  " basins without an assessable retained pair omitted.")
