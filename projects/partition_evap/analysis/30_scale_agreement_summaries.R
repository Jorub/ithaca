# Coarse agreement transitions and scale-transfer summaries ----
library(data.table)
source("source/partition_evap_analysis.R")

aggregation_scales <- c(1, 2, 4, 8)
higher_agreement_area_threshold <- .5
fine <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                        "magnitude_agreement_scale_transfer.rds")))
stopifnot(!anyDuplicated(fine[, .(lon, lat)]),
          length(higher_agreement_area_threshold) == 1, between(higher_agreement_area_threshold, 0, 1))
levels <- c("Low", "Below average", "Average", "Above average", "High")
transition_cols <- c(Other = "#D9D9D9", Persistent = "#56B4E9",
                      Emergent = "#006837", Lost = "#D55E00")
higher <- c("High", "Above average")
thresholds_siqr <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "thresholds_sIQR.RDS"))
thresholds_distribution <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                            "thresholds_distribution_agreement.RDS"))
scale_data <- list()
for (scale in aggregation_scales) {
  coords <- paste0("deg_", scale, c("_lon", "_lat"))
  siqr_col <- paste0("sIQR_", scale, "deg")
  min_cells <- get(paste0("min_", scale, "_deg_N"), inherits = TRUE)
  mag <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                         paste0("magnitude_agreement_", scale, "deg.rds"))))
  dist <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                         paste0("distribution_agreement_", scale, "deg.rds"))))
  stopifnot(!anyDuplicated(mag[, ..coords]), !anyDuplicated(dist[, ..coords]))
  mag <- mag[, c(coords, siqr_col, "rel_dataset_agreement"), with = FALSE]
  dist <- dist[, c(coords, "index", "dist_dataset_agreement"), with = FALSE]
  fractions <- fine[, .(
    N_fine = .N, area = sum(area, na.rm = TRUE),
    higher_magnitude_fraction = sum(area[rel_dataset_agreement %in% higher], na.rm = TRUE) /
      sum(area, na.rm = TRUE),
    higher_distribution_fraction = sum(area[dist_dataset_agreement %in% higher], na.rm = TRUE) /
      sum(area, na.rm = TRUE)
  ), by = coords]
  mag <- merge(mag, fractions, by = coords)[N_fine > min_cells & area > 0]
  dist <- merge(dist, fractions, by = coords)[N_fine > min_cells & area > 0]
  mag[, magnitude_class := factor(as.character(rel_dataset_agreement), levels = levels)]
  dist[, distribution_class := factor(as.character(dist_dataset_agreement), levels = levels)]
  mag[, transition := factor(fcase(
    is.na(magnitude_class) | !is.finite(higher_magnitude_fraction), NA_character_,
    magnitude_class %in% higher & higher_magnitude_fraction >= higher_agreement_area_threshold, "Persistent",
    magnitude_class %in% higher & higher_magnitude_fraction < higher_agreement_area_threshold, "Emergent",
    !magnitude_class %in% higher & higher_magnitude_fraction >= higher_agreement_area_threshold, "Lost",
    default = "Other"
  ), levels = names(transition_cols))]
  dist[, transition := factor(fcase(
    is.na(distribution_class) | !is.finite(higher_distribution_fraction), NA_character_,
    distribution_class %in% higher & higher_distribution_fraction >= higher_agreement_area_threshold, "Persistent",
    distribution_class %in% higher & higher_distribution_fraction < higher_agreement_area_threshold, "Emergent",
    !distribution_class %in% higher & higher_distribution_fraction >= higher_agreement_area_threshold, "Lost",
    default = "Other"
  ), levels = names(transition_cols))]
  # Preserve the alternative fixed fine-grid reference for supporting tables.
  mag[, fine_reference_class := factor(fcase(
    get(siqr_col) > thresholds_siqr[5], "Low",
    get(siqr_col) > thresholds_siqr[4], "Below average",
    get(siqr_col) > thresholds_siqr[3], "Average",
    get(siqr_col) > thresholds_siqr[2], "Above average",
    get(siqr_col) <= thresholds_siqr[2], "High", default = NA_character_
  ), levels = levels)]
  dist[, fine_reference_class := factor(fcase(
    index > thresholds_distribution[5], "High",
    index > thresholds_distribution[4], "Above average",
    index > thresholds_distribution[3], "Average",
    index > thresholds_distribution[2], "Below average",
    index <= thresholds_distribution[2], "Low", default = NA_character_
  ), levels = levels)]
  # The original pattern maps merge the two metrics on common coarse cells.
  mag_common <- mag[dist[, ..coords], on = coords, nomatch = 0]
  dist_common <- dist[mag[, ..coords], on = coords, nomatch = 0]
  mag_plot <- mag_common[, .(lon = get(coords[1]), lat = get(coords[2]), value = magnitude_class)]
  dist_plot <- dist_common[, .(lon = get(coords[1]), lat = get(coords[2]), value = distribution_class)]
  mag_change <- mag[, .(lon = get(coords[1]), lat = get(coords[2]), value = transition)]
  dist_change <- dist[, .(lon = get(coords[1]), lat = get(coords[2]), value = transition)]
  scale_data[[as.character(scale)]] <- list(fractions = fractions, magnitude_data = mag, distribution_data = dist,
    plot_data = list(magnitude = mag_plot, distribution = dist_plot,
      magnitude_transition = mag_change, distribution_transition = dist_change))
}
saveRDS(scale_data, file.path(PATH_SAVE_PARTITION_EVAP, "scale_agreement_context.rds"))

# Eight-degree heatmap counts -------------------------------------------------
sIQR_breaks <- c(0, 0.1, 0.15, 0.2, 0.25, 0.3, 0.75)
match_ratio_breaks <- seq(0, 0.8, 0.1)
fraction_levels <- c(
  "0%", ">0-10%", "10-20%", "20-30%", "30-40%", "40-50%",
  "50-60%", "60-70%", "70-80%", "80-90%", "90-100%"
)
share_levels <- c(
  "0%", ">0-10%", "10-20%", "20-40%", "40-60%", "60-80%", "80-100%"
)
# Eight-degree context has a different display coverage rule from the maps.
agreement_stats_scale_deg_8 <- merge(unique(fine[, .(deg_8_lon, deg_8_lat, sIQR_8deg)]),
  scale_data[["8"]]$fractions, by = c("deg_8_lon", "deg_8_lat"))
setnames(agreement_stats_scale_deg_8,
  c("area", "N_fine", "higher_magnitude_fraction", "higher_distribution_fraction"),
  c("area_8deg", "N_8deg", "higher_agreement_frac_8deg", "higher_distribution_frac_8deg"))
# With complete five-class coverage, the lower area is the complementary
# Low + Below-average fraction, recorded explicitly rather than inferred.
lower_fractions <- fine[, .(
  lower_agreement_frac_8deg = sum(area[rel_dataset_agreement %in% c("Low", "Below average")]) / sum(area),
  lower_distribution_frac_8deg = sum(area[dist_dataset_agreement %in% c("Low", "Below average")]) / sum(area)
), .(deg_8_lon, deg_8_lat)]
agreement_stats_scale_deg_8 <- merge(agreement_stats_scale_deg_8, lower_fractions,
  by = c("deg_8_lon", "deg_8_lat"))
agreement_deg_8_filt <- agreement_stats_scale_deg_8[N_8deg >= 128 & area_8deg >= 1e+11]

# Distribution agreement at 8 degrees ----
# Use existing KS results rather than rerunning tests. Starting from the
# pairwise table retains coarse cells with valid tests but zero matches.
distribution_8deg <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "distribution_agreement_index_gridwise_8deg.rds")))
distribution_8deg[, match_ratio := index]

distribution_8deg <- merge(
  agreement_stats_scale_deg_8[, .(
    deg_8_lon, deg_8_lat, area_8deg, N_8deg,
    higher_distribution_frac_8deg, lower_distribution_frac_8deg
  )],
  distribution_8deg, by = c("deg_8_lon", "deg_8_lat")
)
distribution_8deg <- distribution_8deg[
  N_8deg >= 128 & area_8deg >= 1e+11
]
stopifnot(!anyDuplicated(distribution_8deg[, .(deg_8_lon, deg_8_lat)]))

# Heatmap data ----
# Keep one observation per coarse cell, metric and fine-grid agreement group.
magnitude_heatmap_cells <- agreement_deg_8_filt[, .(
  deg_8_lon, deg_8_lat,
  metric = "Magnitude",
  aggregated_value = sIQR_8deg,
  Higher = higher_agreement_frac_8deg,
  Lower = lower_agreement_frac_8deg
)]
distribution_heatmap_cells <- distribution_8deg[, .(
  deg_8_lon, deg_8_lat,
  metric = "Distribution",
  aggregated_value = match_ratio,
  Higher = higher_distribution_frac_8deg,
  Lower = lower_distribution_frac_8deg
)]

heatmap_cells <- rbind(magnitude_heatmap_cells, distribution_heatmap_cells)
heatmap_cells <- heatmap_cells[is.finite(aggregated_value)]

# Display the requested ranges: sIQR up to 0.75 and match ratio up to 0.8.
heatmap_cells[metric == "Magnitude", coarse_bin := as.character(cut(
  aggregated_value, breaks = sIQR_breaks,
  include.lowest = TRUE, right = FALSE
))]
heatmap_cells[metric == "Distribution", coarse_bin := as.character(cut(
  aggregated_value, breaks = match_ratio_breaks,
  include.lowest = TRUE, right = TRUE
))]

magnitude_bin_levels <- levels(cut(
  numeric(0), breaks = sIQR_breaks,
  include.lowest = TRUE, right = FALSE
))
distribution_bin_levels <- levels(cut(
  numeric(0), breaks = match_ratio_breaks,
  include.lowest = TRUE, right = TRUE
))

heatmap_long <- melt(
  heatmap_cells,
  id.vars = c("deg_8_lon", "deg_8_lat", "metric",
              "aggregated_value", "coarse_bin"),
  measure.vars = c("Higher", "Lower"),
  variable.name = "agreement_group",
  value.name = "area_fraction"
)
heatmap_long <- heatmap_long[
  !is.na(coarse_bin) & is.finite(area_fraction)
]

heatmap_long[, fraction_bin := fcase(
  area_fraction == 0, "0%",
  area_fraction <= 0.1, ">0-10%",
  area_fraction <= 0.2, "10-20%",
  area_fraction <= 0.3, "20-30%",
  area_fraction <= 0.4, "30-40%",
  area_fraction <= 0.5, "40-50%",
  area_fraction <= 0.6, "50-60%",
  area_fraction <= 0.7, "60-70%",
  area_fraction <= 0.8, "70-80%",
  area_fraction <= 0.9, "80-90%",
  default = "90-100%"
)]

heatmap_counts <- heatmap_long[, .(N = .N),
                               .(metric, agreement_group, coarse_bin, fraction_bin)
]

# Complete the grid to distinguish zero counts from unsampled coarse bins.
magnitude_grid <- CJ(
  agreement_group = c("Higher", "Lower"),
  coarse_bin = magnitude_bin_levels,
  fraction_bin = fraction_levels
)
magnitude_grid[, metric := "Magnitude"]

distribution_grid <- CJ(
  agreement_group = c("Higher", "Lower"),
  coarse_bin = distribution_bin_levels,
  fraction_bin = fraction_levels
)
distribution_grid[, metric := "Distribution"]

heatmap_data <- merge(
  rbind(magnitude_grid, distribution_grid),
  heatmap_counts,
  by = c("metric", "agreement_group", "coarse_bin", "fraction_bin"),
  all.x = TRUE
)
heatmap_data[is.na(N), N := 0L]

# As in the original heatmap, each populated column sums to 100%.
# These are counts of coarse cells; fine-grid fractions remain area weighted.
heatmap_data[, N_bin := sum(N),
             .(metric, agreement_group, coarse_bin)]
heatmap_data[, proportion := fifelse(N_bin > 0, N / N_bin, NA_real_)]
heatmap_data[, fraction_bin := factor(fraction_bin,
                                      levels = fraction_levels)]

heatmap_data[, share_bin := fcase(
  is.na(proportion), NA_character_,
  proportion == 0, "0%",
  proportion <= 0.1, ">0-10%",
  proportion <= 0.2, "10-20%",
  proportion <= 0.4, "20-40%",
  proportion <= 0.6, "40-60%",
  proportion <= 0.8, "60-80%",
  default = "80-100%"
)]
heatmap_data[, share_bin := factor(share_bin, levels = share_levels)]

saveRDS(list(data = heatmap_data, magnitude_bins = magnitude_bin_levels,
  distribution_bins = distribution_bin_levels, fraction_levels = fraction_levels, share_levels = share_levels), file.path(PATH_SAVE_PARTITION_EVAP, "scale_transfer_heatmap.rds"))
