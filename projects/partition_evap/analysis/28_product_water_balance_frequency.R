# Frequency and rank of basin water-balance retention by product --------------
library(data.table)
source("source/partition_evap_analysis.R")

# Configuration ---------------------------------------------------------------
wb_tolerance <- .10
output_file <- file.path(PATH_SAVE_PARTITION_EVAP, "product_water_balance_frequency.rds")
output_table <- file.path(PATH_SAVE_PARTITION_EVAP_TABLES, "product_water_balance_frequency.csv")

# Use the same basin means, period and inclusive threshold as product retention.
status <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_pair_product_status.rds")))
reference_basins <- as.character(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))$BasinID)
stopifnot(isTRUE(all.equal(attr(status, "wb_tolerance"), wb_tolerance)),
  !anyDuplicated(reference_basins), length(reference_basins) > 0)
status[, `:=`(ma_basin = as.character(ma_basin), dataset = as.character(dataset))]
stopifnot(!anyDuplicated(status[, .(ma_basin, dataset)]),
  all(status$dataset %in% ANALYSIS_DATASETS), all(status$ma_basin %in% reference_basins))
complete <- CJ(dataset = ANALYSIS_DATASETS, ma_basin = reference_basins)
status <- merge(complete, status, by = c("dataset", "ma_basin"), all.x = TRUE)
status[, assessable := is.finite(mean_evap) & is.finite(water_balance) & water_balance > 0]
status[, relative_difference := fifelse(assessable, (mean_evap - water_balance) / water_balance, NA_real_)]
status[, within_10pct := assessable & abs(relative_difference) <= wb_tolerance]
stopifnot(!anyNA(status[assessable == TRUE, retained]),
  all(status[assessable == TRUE, within_10pct == retained]))
frequency <- status[, .(N_basins = .N, N_assessed_basins = sum(assessable),
  N_unassessed_basins = sum(!assessable), N_within_10pct = sum(within_10pct)), dataset]
frequency[, basin_frequency_pct := fifelse(N_assessed_basins > 0,
  100 * N_within_10pct / N_assessed_basins, NA_real_)]
frequency[, rank := frank(-basin_frequency_pct, ties.method = "min", na.last = "keep")]
setorder(frequency, rank, dataset)
attr(frequency, "definitions") <- list(wb_tolerance = wb_tolerance,
  threshold = "absolute (product basin mean - water balance) / water balance <= 0.10",
  time_period = "existing water-balance retention period (2000-2016)",
  denominator = "assessed basins per product; each basin counts once, without area weighting",
  rank = "descending basin frequency; exact ties share minimum rank")
dir.create(PATH_SAVE_PARTITION_EVAP_TABLES, recursive = TRUE, showWarnings = FALSE)
saveRDS(frequency, output_file)
fwrite(frequency, output_table)
message("Saved water-balance retention frequencies and ranks for ", nrow(frequency), " products.")
