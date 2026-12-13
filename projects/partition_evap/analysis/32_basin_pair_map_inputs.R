# Selected basin product-pair map inputs ----
library(data.table)
source("source/partition_evap_analysis.R")

example_file <- "projects/partition_evap/figures_manuscript/basin_examples.csv"
excluded_example_products <- EXCLUDED_DATASETS
examples <- fread(example_file, colClasses = c(ma_basin = "character"))
stopifnot(!any(examples$product_a %in% excluded_example_products),
          !any(examples$product_b %in% excluded_example_products))
pair_summary <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                                "basin_product_pair_summary.rds")))
# Select the requested product pairs ----
examples <- copy(examples)
pair_summary <- copy(pair_summary)
examples[, ma_basin := as.character(ma_basin)]
pair_summary[, ma_basin := as.character(ma_basin)]
examples[, `:=`(product_1 = pmin(product_a, product_b), product_2 = pmax(product_a, product_b))]
pair_summary[, `:=`(product_1 = pmin(as.character(dataset.x), as.character(dataset.y)),
              product_2 = pmax(as.character(dataset.x), as.character(dataset.y)))]
stopifnot(!anyDuplicated(pair_summary[, .(ma_basin, product_1, product_2)]),
          !anyDuplicated(examples[, .(ma_basin, product_1, product_2)]),
          all(examples$product_a != examples$product_b))
selected <- merge(examples, pair_summary, by = c("ma_basin", "product_1", "product_2"), all.x = TRUE)
stopifnot(nrow(selected) == nrow(examples), all(selected$both_retained %in% TRUE),
          all(!is.na(selected$dataset.x)), all(!is.na(selected$dataset.y)))
setorder(selected, panel_order)
selected_pairs <- selected
gallery_pairs <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_compensating_pairs_by_gap.rds")))
gallery_pairs[, ma_basin := as.character(ma_basin)]
requested_pairs <- copy(selected_pairs)
selected_pairs <- unique(rbindlist(list(selected_pairs[, .(ma_basin, dataset.x, dataset.y)],
  gallery_pairs[, .(ma_basin, dataset.x, dataset.y)])))
agreement_grid <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "dataset_agreement_grid_wise.rds"
)))
agreement_grid[, ma_basin := as.character(ma_basin)]
grid_lookup <- agreement_grid[
  ma_basin %in% selected_pairs$ma_basin & is.finite(area) & area > 0,
  .(lon, lat, ma_basin)
]
stopifnot(!anyDuplicated(grid_lookup[, .(lon, lat)]))
query_grid <- merge(
  grid_lookup, selected_pairs[, .(ma_basin, dataset.x, dataset.y)],
  by = "ma_basin", allow.cartesian = TRUE
)
diff_pp <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "product_pair_difference_gridwise.rds"
)))
if (!identical(attr(diff_pp, "sym_rel_diff_definition"), "cellwise_pair_mean") ||
    !all(c("evap_mean.x", "evap_mean.y") %in% names(diff_pp))) {
  stop("Regenerate product_pair_difference_gridwise.rds with analysis/17_grid_pair_differences.R.")
}
pair_grid <- diff_pp[
  query_grid, on = .(lon, lat, dataset.x, dataset.y), nomatch = 0,
  .(ma_basin = i.ma_basin, lon, lat, dataset.x, dataset.y,
    evap_mean.x, evap_mean.y, et_delta, abs_et_delta, pair_mean_et, sym_rel_diff)
]
rm(diff_pp, query_grid, agreement_grid)
pair_grid <- pair_grid[
  is.finite(evap_mean.x) & is.finite(evap_mean.y) &
    is.finite(et_delta) & is.finite(abs_et_delta) & is.finite(pair_mean_et)
]
stopifnot(!anyDuplicated(pair_grid[
  , .(ma_basin, lon, lat, dataset.x, dataset.y)
]))
mapped_pairs <- unique(pair_grid[, .(ma_basin, dataset.x, dataset.y)])
stopifnot(nrow(mapped_pairs) == nrow(selected_pairs))

selected_pairs <- requested_pairs
example_grid <- merge(pair_grid, selected_pairs[, .(ma_basin, dataset.x, dataset.y, product_a)],
  by = c("ma_basin", "dataset.x", "dataset.y"))
example_grid[, `:=`(product_a_et = fifelse(product_a == dataset.x, evap_mean.x, evap_mean.y),
  product_b_et = fifelse(product_a == dataset.x, evap_mean.y, evap_mean.x),
  et_delta = fifelse(product_a == dataset.x, et_delta, -et_delta))]
statistics <- selected_pairs[, .(
  panel = letters[panel_order], basin = basin_name, basin_id = ma_basin,
  product_a, product_b,
  basin_difference_percent = 100 * aggregated_sym_rel_diff,
  median_grid_cell_difference_percent = 100 * median_sym_rel_diff,
  area_above_20_percent = 100 * large_difference_fraction,
  spatial_compensation_percent = 100 * compensation
)]
saveRDS(statistics, file.path(PATH_SAVE_PARTITION_EVAP, "basin_example_statistics.rds"))
saveRDS(list(selected_pairs = selected_pairs, gallery_pairs = gallery_pairs, pair_grid = pair_grid, example_grid = example_grid), file.path(PATH_SAVE_PARTITION_EVAP, "basin_pair_map_inputs.rds"))
