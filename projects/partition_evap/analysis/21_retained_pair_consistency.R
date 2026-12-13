# Retained-pair consistency summaries -----------------------------------------
library(data.table)
library(sf)
source("source/partition_evap_analysis.R")

# Configuration ---------------------------------------------------------------
wb_tolerance <- .10
gap_threshold_pp <- 10
large_difference_threshold <- .20
joint_area_limit <- .20
area_limits <- joint_area_limit
gap_tolerance_pp <- 100 * .Machine$double.eps
area_tolerance <- 10 * .Machine$double.eps

# Compact inputs from stage 18; no global grid data or pair selection ----
pair_summary <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "basin_product_pair_summary.rds"
)))
product_status <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "basin_pair_product_status.rds"
)))
ma_sf <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
stopifnot(
  isTRUE(all.equal(attr(pair_summary, "wb_tolerance"), wb_tolerance)),
  isTRUE(all.equal(attr(product_status, "wb_tolerance"), wb_tolerance))
)
if (!"large_difference_fraction" %in% names(pair_summary) ||
    !isTRUE(all.equal(attr(pair_summary, "large_difference_threshold"),
                     large_difference_threshold))) {
  stop("Rerun analysis/18_basin_pair_summaries.R to calculate area with pairwise difference >20%.")
}
pair_summary[, ma_basin := as.character(ma_basin)]
product_status[, ma_basin := as.character(ma_basin)]
ma_sf$BasinID <- as.character(ma_sf$BasinID)
stopifnot(
  !anyDuplicated(product_status[, .(ma_basin, dataset)]),
  !anyDuplicated(pair_summary[, .(
    ma_basin, product_1 = pmin(as.character(dataset.x), as.character(dataset.y)),
    product_2 = pmax(as.character(dataset.x), as.character(dataset.y))
  )]),
  all(pair_summary$dataset.x != pair_summary$dataset.y),
  !anyDuplicated(ma_sf$BasinID),
  all(product_status$ma_basin %in% ma_sf$BasinID)
)

# Every retained combination counts once, with equal weight across pairs.
retained_pairs <- copy(pair_summary[both_retained %in% TRUE])
retention_x <- product_status[, .(ma_basin, dataset.x = dataset,
                                  retained_x_check = retained)]
retention_y <- product_status[, .(ma_basin, dataset.y = dataset,
                                  retained_y_check = retained)]
retained_pairs <- merge(retained_pairs, retention_x,
                          by = c("ma_basin", "dataset.x"), all.x = TRUE)
retained_pairs <- merge(retained_pairs, retention_y,
                          by = c("ma_basin", "dataset.y"), all.x = TRUE)
stopifnot(all(retained_pairs$retained_x_check %in% TRUE),
          all(retained_pairs$retained_y_check %in% TRUE))
retained_pairs[, c("retained_x_check", "retained_y_check") := NULL]
retained_pairs[, gap_pp :=
                 100 * abs(median_sym_rel_diff - aggregated_sym_rel_diff)]
# Use one common assessable-pair denominator for the map and both criteria.
# Keep missing pairwise metrics unavailable and retain their counts.
retained_pairs[, assessable :=
  is.finite(gap_pp) & is.finite(median_sym_rel_diff) &
    median_sym_rel_diff >= 0 & is.finite(large_difference_fraction) &
    large_difference_fraction >= 0 & large_difference_fraction <= 1]
retained_pairs[, gap_pass :=
  assessable & gap_pp < gap_threshold_pp - gap_tolerance_pp]
retained_pairs[, area_pass :=
  assessable & large_difference_fraction <= joint_area_limit + area_tolerance]
retained_pairs[, joint_pass := gap_pass & area_pass]
retained_pairs[, consistency_class := fcase(
  !assessable, NA_character_,
  joint_pass, "Consistent across scales; large differences limited",
  gap_pass, "Consistent across scales; large differences widespread",
  area_pass, "Different across scales; large differences limited",
  default = "Different across scales; large differences widespread"
)]
pair_counts <- retained_pairs[, .(
  N_retained_pairs = .N,
  N_assessable_pairs = sum(assessable),
  N_gap_pass = sum(gap_pass, na.rm = TRUE),
  N_joint_pass = sum(joint_pass, na.rm = TRUE)
), .(ma_basin)]
for (area_limit in area_limits) {
  count_column <- paste0("N_area_", 100 * area_limit)
  area_counts <- retained_pairs[, .(N_pass = sum(
    assessable & large_difference_fraction <= area_limit + area_tolerance,
    na.rm = TRUE
  )), .(ma_basin)]
  pair_counts[area_counts, on = "ma_basin", (count_column) := i.N_pass]
}

# Include all basins, including those without an assessable retained pair.
basin_names <- as.data.table(st_drop_geometry(ma_sf))[
  , .(ma_basin = BasinID, basin_name = Name)
]
retained_counts <- product_status[, .(
  N_products = .N, N_retained = sum(retained)
), .(ma_basin)]
basin_summary <- merge(basin_names, retained_counts, by = "ma_basin", all.x = TRUE)
basin_summary <- merge(basin_summary, pair_counts, by = "ma_basin", all.x = TRUE)
count_columns <- c("N_retained_pairs", "N_assessable_pairs", "N_gap_pass",
                    "N_joint_pass", paste0("N_area_", 100 * area_limits))
for (count_column in count_columns) {
  set(basin_summary, which(is.na(basin_summary[[count_column]])), count_column, 0L)
}
basin_summary[, `:=`(
  N_possible_pairs = N_retained * (N_retained - 1) / 2,
  N_unassessable_pairs = N_retained * (N_retained - 1) / 2 - N_assessable_pairs,
  proportion_gap = fifelse(N_assessable_pairs > 0,
                            N_gap_pass / N_assessable_pairs, NA_real_),
  proportion_joint = fifelse(N_assessable_pairs > 0,
                              N_joint_pass / N_assessable_pairs, NA_real_)
)]
stopifnot(all(basin_summary$N_retained_pairs <= basin_summary$N_possible_pairs,
              na.rm = TRUE))
area_proportion_columns <- paste0("proportion_area_", 100 * area_limits)
for (area_index in seq_along(area_limits)) {
  basin_summary[, (area_proportion_columns[area_index]) := fifelse(
    N_assessable_pairs > 0,
    get(paste0("N_area_", 100 * area_limits[area_index])) / N_assessable_pairs,
    NA_real_
  )]
}
setorder(basin_summary, ma_basin)

# Partition the same assessable pairs into four mutually exclusive classes.
area_count_column <- paste0("N_area_", 100 * joint_area_limit)
basin_summary[, `:=`(
  N_gap_only = N_gap_pass - N_joint_pass,
  N_area_only = get(area_count_column) - N_joint_pass,
  N_neither = N_assessable_pairs - N_gap_pass -
    get(area_count_column) + N_joint_pass
)]
class_count_columns <- c("N_joint_pass", "N_gap_only", "N_area_only", "N_neither")
stopifnot(
  all(as.matrix(basin_summary[, ..class_count_columns]) >= 0),
  all(rowSums(basin_summary[, ..class_count_columns]) ==
        basin_summary$N_assessable_pairs)
)


# Export analysis results independently of figure rendering -------------------
settings <- list(wb_tolerance = wb_tolerance, gap_threshold_pp = gap_threshold_pp,
  large_difference_threshold = large_difference_threshold,
  joint_area_limit = joint_area_limit,
  denominator = "retained pairs with both differences and valid area fraction")
attr(basin_summary, "criteria") <- settings
attr(retained_pairs, "criteria") <- settings
saveRDS(basin_summary, file.path(PATH_SAVE_PARTITION_EVAP, "retained_pair_consistency_summary.rds"))
saveRDS(retained_pairs, file.path(PATH_SAVE_PARTITION_EVAP, "retained_pair_consistency_pairs.rds"))
dir.create(PATH_SAVE_PARTITION_EVAP_TABLES, recursive = TRUE, showWarnings = FALSE)
fwrite(basin_summary, file.path(PATH_SAVE_PARTITION_EVAP_TABLES, "retained_pair_consistency_summary.csv"))
message("Recalculated consistency for ", nrow(basin_summary), " basins; ",
  sum(basin_summary$N_assessable_pairs == 0), " without an assessable retained pair.")
