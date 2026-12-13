# Rebuild Figure 1 inputs at the configured example coordinates ----
library(data.table)
source("source/partition_evap_analysis.R")
# Read the selected locations explicitly; refresh every estimate and class.
locations <- fread("projects/partition_evap/figures_manuscript/figure1_locations.csv")[
  , .(lon, lat, example_label, selection_type)]
stopifnot(!anyDuplicated(locations[, .(lon, lat)]))
agreement <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "dataset_agreement_grid_wise.rds")))
selected_locations <- merge(locations, agreement, by = c("lon", "lat"), all.x = TRUE)
stopifnot(nrow(selected_locations) == nrow(locations),
          all(is.finite(selected_locations$std_quant_range)),
          all(is.finite(selected_locations$match_ratio)))
annual <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "evap_datasets_clean.rds")))
figure1_timeseries <- merge(annual[locations, on = .(lon, lat), nomatch = 0],
  selected_locations[, !c("example_label", "selection_type"), with = FALSE], by = c("lon", "lat"))
setorder(figure1_timeseries, example_label, dataset, year)
saveRDS(selected_locations, file.path(PATH_SAVE_PARTITION_EVAP, "figure1_selected_locations.rds"))
saveRDS(figure1_timeseries, file.path(PATH_SAVE_PARTITION_EVAP, "figure1_timeseries.rds"))
