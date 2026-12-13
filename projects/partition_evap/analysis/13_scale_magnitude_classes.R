# Magnitude-agreement classes after applying coarse-cell coverage ----
library(data.table)
source("source/partition_evap_analysis.R")

# Configuration ----
aggregation_scales <- c(1, 2, 4, 8)
class_probabilities <- c(.1, .3, .7, .9)
agreement_levels <- c("Low", "Below average", "Average", "Above average", "High")

# Count eligible fine-grid cells before estimating coarse class thresholds ----
fine <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                        "magnitude_agreement_scale_transfer.rds")))

for (scale in aggregation_scales) {
  coords <- paste0("deg_", scale, c("_lon", "_lat"))
  metric <- paste0("sIQR_", scale, "deg")
  min_cells <- get(paste0("min_", scale, "_deg_N"))
  coverage <- fine[, .(N_fine = .N), by = coords]
  agreement <- unique(fine[, c(coords, metric), with = FALSE])
  stopifnot(!anyDuplicated(agreement[, ..coords]))
  agreement <- merge(agreement, coverage, by = coords)[
    N_fine > min_cells & is.finite(get(metric))
  ]
  thresholds <- quantile(agreement[[metric]], class_probabilities)
  agreement[, rel_dataset_agreement := factor(fcase(
    get(metric) <= thresholds[1], "High",
    get(metric) <= thresholds[2], "Above average",
    get(metric) <= thresholds[3], "Average",
    get(metric) <= thresholds[4], "Below average",
    default = "Low"
  ), levels = agreement_levels, ordered = TRUE)]
  attr(agreement, "thresholds") <- thresholds
  attr(agreement, "min_fine_cells_exclusive") <- min_cells
  saveRDS(agreement, file.path(PATH_SAVE_PARTITION_EVAP,
                               paste0("magnitude_agreement_", scale, "deg.rds")))
}
