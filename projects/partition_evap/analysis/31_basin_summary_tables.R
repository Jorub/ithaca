# Basin accuracy, retention and pairwise filtering summaries ----
library(data.table)
source("source/partition_evap_analysis.R")

library(sf)

agreement_years <- 2000:2019
wb_tolerance <- .10
excluded_datasets <- EXCLUDED_DATASETS
wb_levels <- c("Below -10%", "Within 10%", "Above +10%")

# Data ----
# Figure 5a preparation supplies product means and water balance for 2000-2016.
basin_data <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "ma_basins_comparison.rds"
)))
basin_annual <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "interannual_variance_ma_basin.rds"
)))
basin_distribution <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "distribution_agreement_index_ma_basin.rds"
)))

basin_data[, ma_basin := as.character(ma_basin)]
basin_annual[, ma_basin := as.character(ma_basin)]
basin_distribution[, ma_basin := as.character(ma_basin)]
basin_annual[, year := as.integer(as.character(year))]

basin_data <- basin_data[
  dataset != "Ma" & !dataset %in% excluded_datasets &
    is.finite(mean_evap) & is.finite(water_balance) & water_balance > 0
]
stopifnot(
  !anyDuplicated(basin_data[, .(ma_basin, dataset)]),
  !anyDuplicated(basin_distribution[, .(ma_basin)])
)

# Full-period product agreement ----
# These metrics describe agreement among products, independent of water balance.
basin_annual <- basin_annual[
  year %in% agreement_years & dataset != "Ma" &
    !dataset %in% excluded_datasets & is.finite(evap_mean)
]
stopifnot(!anyDuplicated(basin_annual[, .(ma_basin, dataset, year)]))

basin_product_means <- basin_annual[, .(
  agreement_mean_et = mean(evap_mean)
), .(ma_basin, dataset)]
basin_magnitude <- basin_product_means[, .(
  sIQR = IQR(agreement_mean_et) / median(agreement_mean_et)
), .(ma_basin)]

# Use the existing basin match ratios, including genuine zeros if present.
basin_distribution <- basin_distribution[, .(
  ma_basin, basin_match_ratio = index
)]
stopifnot(all(
  is.na(basin_distribution$basin_match_ratio) |
    between(basin_distribution$basin_match_ratio, 0, 1)
))

# Water-balance comparison ----
basin_data[, mean_RE := (mean_evap - water_balance) / water_balance]
basin_data[, absolute_RE := abs(mean_RE)]

# Summarise the ET products only. The reference is not an ensemble member.
basin_summary <- basin_data[, .(
  ensemble_median_et = median(mean_evap),
  water_balance = first(water_balance),
  N_products = .N,
  rel_da_higher = first(rel_da_higher),
  dist_da_higher = first(dist_da_higher),
  joint_da_higher = first(joint_da_higher),
  continent_abr = first(continent_abr)
), .(ma_basin)]
basin_summary[, median_RE :=
                (ensemble_median_et - water_balance) / water_balance]
basin_summary[, absolute_median_RE := abs(median_RE)]
basin_summary[, median_wb_class := factor(fcase(
  median_RE < -wb_tolerance, "Below -10%",
  median_RE > wb_tolerance, "Above +10%",
  default = "Within 10%"
), levels = wb_levels)]

basin_summary <- merge(basin_summary, basin_magnitude,
                       by = "ma_basin", all.x = TRUE)
basin_summary <- merge(basin_summary, basin_distribution,
                       by = "ma_basin", all.x = TRUE)
stopifnot(!anyDuplicated(basin_summary[, .(ma_basin)]))

# Replace any older basin sIQR values with the full-period metric.
basin_data[, sIQR := NULL]
basin_data <- merge(
  basin_data,
  basin_summary[, .(ma_basin, sIQR, basin_match_ratio, median_wb_class)],
  by = "ma_basin", all.x = TRUE
)

# Descriptive counts, without retrospective best-product ranking or a new model.
basin_summary[, within_wb_tolerance := absolute_median_RE <= wb_tolerance]
product_counts <- basin_data[, .(
  N_below_tolerance = sum(mean_RE < -wb_tolerance),
  N_within_tolerance = sum(abs(mean_RE) <= wb_tolerance),
  N_above_tolerance = sum(mean_RE > wb_tolerance)
), ma_basin]
basin_summary <- merge(basin_summary, product_counts, by = "ma_basin", all.x = TRUE)
acceptance_counts <- basin_summary[, .(
  N_basins = .N, N_median_within_tolerance = sum(within_wb_tolerance),
  proportion_median_within_tolerance = mean(within_wb_tolerance)
)]
saveRDS(list(products = basin_data, basins = basin_summary, acceptance_counts = acceptance_counts), file.path(PATH_SAVE_PARTITION_EVAP, "basin_accuracy_summary.rds"))

# Product retention and excluded-product directions ---------------------------
products <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_pair_product_status.rds")))
stopifnot(isTRUE(all.equal(attr(products, "wb_tolerance"), wb_tolerance)))
products[, ma_basin := as.character(ma_basin)]
retention <- products[, .(N_products = .N, N_retained = sum(retained),
  N_below = sum(mean_RE < -wb_tolerance), N_above = sum(mean_RE > wb_tolerance)), ma_basin]
retention[, N_excluded := N_below + N_above]
retention[, `:=`(share_below = fifelse(N_excluded > 0, -N_below / N_excluded, NA_real_),
  share_above = fifelse(N_excluded > 0, N_above / N_excluded, NA_real_))]
basins <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
basins$BasinID <- as.character(basins$BasinID)
retention <- merge(as.data.table(st_drop_geometry(basins))[, .(ma_basin = BasinID, basin_name = Name)],
  retention, by = "ma_basin", all.x = TRUE)
saveRDS(retention, file.path(PATH_SAVE_PARTITION_EVAP, "basin_product_retention_counts.rds"))

# Pair-first filtering changes ------------------------------------------------
pairs <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_product_pair_summary.rds")))
stopifnot(isTRUE(all.equal(attr(products, "wb_tolerance"), wb_tolerance)),
          isTRUE(all.equal(attr(pairs, "wb_tolerance"), wb_tolerance)))
# Summarise full and retained pairs ----
pairs <- copy(pairs)
pairs[, ma_basin := as.character(ma_basin)]
products <- copy(products)
products[, ma_basin := as.character(ma_basin)]
stopifnot(!anyDuplicated(products[, .(ma_basin, dataset)]),
          !anyDuplicated(pairs[, .(ma_basin, dataset.x, dataset.y)]))
summary <- copy(retention[, .(ma_basin, N_products, N_retained)])
aggregate <- pairs[is.finite(aggregated_sym_rel_diff), .(
  aggregated_full = median(aggregated_sym_rel_diff),
  aggregated_retained = if (any(both_retained %in% TRUE)) {
    median(aggregated_sym_rel_diff[both_retained %in% TRUE])
  } else NA_real_
), ma_basin]
local <- pairs[is.finite(median_sym_rel_diff), .(
  grid_full = median(median_sym_rel_diff),
  grid_retained = if (any(both_retained %in% TRUE)) {
    median(median_sym_rel_diff[both_retained %in% TRUE])
  } else NA_real_
), ma_basin]
definition <- "median across per-pair area-weighted grid-cell medians"
summary <- merge(summary, local, by = "ma_basin", all.x = TRUE)
summary <- merge(summary, aggregate, by = "ma_basin", all.x = TRUE)
summary[N_retained < 2, c("grid_full", "grid_retained", "aggregated_full",
                          "aggregated_retained") := NA_real_]
summary[, `:=`(grid_change_pp = 100 * (grid_retained - grid_full),
                aggregated_change_pp = 100 * (aggregated_retained - aggregated_full))]
attr(summary, "grid_summary_definition") <- definition
attr(summary, "aggregated_summary_definition") <-
  "median across pairwise basin-aggregated symmetric relative differences"
attr(summary, "change_definition") <- "filtered minus full, percentage points"
saveRDS(summary, file.path(PATH_SAVE_PARTITION_EVAP, "basin_filtering_change_summary.rds"))

# Compensating retained-pair frequencies ---------------------------------------
gap_threshold_pp <- 10
compensation_threshold <- .50
pairs <- pairs[both_retained %in% TRUE]
pairs[, gap_pp := 100 * (median_sym_rel_diff - aggregated_sym_rel_diff)]
pairs[, assessable := is.finite(gap_pp) & is.finite(compensation)]
pairs[, exception := assessable & gap_pp >= gap_threshold_pp - 100 * .Machine$double.eps &
                      compensation > compensation_threshold]
counts <- pairs[, .(N_assessable = sum(assessable), N_exceptions = sum(exception)), ma_basin]
counts[, proportion := fifelse(N_assessable > 0, N_exceptions / N_assessable, NA_real_)]
summary <- merge(copy(retention), counts, by = "ma_basin", all.x = TRUE)
saveRDS(summary, file.path(PATH_SAVE_PARTITION_EVAP, "basin_compensating_pair_counts.rds"))
