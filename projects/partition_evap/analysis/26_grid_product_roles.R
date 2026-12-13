# Product-level binary roles within each grid-cell ensemble -------------------
library(data.table)
source("source/partition_evap_analysis.R")

# Configuration ---------------------------------------------------------------
quartile_probabilities <- c(.25, .75)
quantile_type <- 7L
match_p_threshold <- .05  # Same strict KS-test matching rule as stage 03.
output_product_file <- file.path(PATH_SAVE_PARTITION_EVAP, "grid_product_role_scores.rds")
output_cell_file <- file.path(PATH_SAVE_PARTITION_EVAP, "grid_product_match_summary.rds")
score_names <- c("score_mean_below_q25", "score_mean_above_q75", "score_mean_central",
  "score_match_below_average", "score_match_at_or_above_average")

# Existing product means and unique unordered pairwise distribution tests ------
means <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "evap_datasets_grid_mean.rds")))
pairs <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ks_test_gridwise.rds")))
existing <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "distribution_agreement_index_gridwise.rds")))
means[, dataset := as.character(dataset)]
pairs[, `:=`(dataset.x = as.character(dataset.x), dataset.y = as.character(dataset.y))]
stopifnot(!anyDuplicated(means[, .(lon, lat, dataset)]),
  all(means$dataset %in% ANALYSIS_DATASETS),
  all(pairs$dataset.x %in% ANALYSIS_DATASETS), all(pairs$dataset.y %in% ANALYSIS_DATASETS),
  all(is.finite(means$evap_mean)), all(is.finite(means$area) & means$area > 0),
  all(pairs$dataset.x != pairs$dataset.y), !anyDuplicated(existing[, .(lon, lat)]))

# Use full-precision type-7 quartiles; preserve the older rounded statistics.
cells <- means[, {
  quartiles <- quantile(evap_mean, quartile_probabilities, type = quantile_type, names = FALSE)
  .(N_products = .N, area = first(area), N_area_values = uniqueN(area),
    mean_et_q25 = quartiles[1], mean_et_q75 = quartiles[2])
}, .(lon, lat)]
stopifnot(all(cells$N_area_values == 1L))
cells <- cells[N_products >= MIN_N_DATASETS]
cells[, N_area_values := NULL]
stopifnot(nrow(cells) > 0, all(cells$N_products <= length(ANALYSIS_DATASETS)))
means <- means[cells[, .(lon, lat)], on = .(lon, lat), nomatch = 0]
pairs <- pairs[cells[, .(lon, lat)], on = .(lon, lat), nomatch = 0]

pairs[, `:=`(product_1 = pmin(dataset.x, dataset.y), product_2 = pmax(dataset.x, dataset.y))]
stopifnot(!anyDuplicated(pairs[, .(lon, lat, product_1, product_2)]))
pairs[, c("product_1", "product_2") := NULL]
# Pair endpoints must be products actually present in that cell.
present <- means[, .(lon, lat, dataset)]
stopifnot(nrow(unique(pairs[, .(lon, lat, dataset = dataset.x)])[!present,
    on = .(lon, lat, dataset)]) == 0L,
  nrow(unique(pairs[, .(lon, lat, dataset = dataset.y)])[!present,
    on = .(lon, lat, dataset)]) == 0L)

coverage <- pairs[, .(N_pair_tests = .N, N_valid_pairs = sum(is.finite(KS_test_p)),
  N_matching_pairs = sum(is.finite(KS_test_p) & KS_test_p > match_p_threshold)), .(lon, lat)]
cells <- merge(cells, coverage, by = c("lon", "lat"), all.x = TRUE)
cells[, N_possible_pairs := N_products * (N_products - 1L) / 2]
# Complete peer comparisons make 100% mean every available product matches every peer.
if (anyNA(cells$N_valid_pairs) || any(cells$N_pair_tests != cells$N_possible_pairs) ||
    any(cells$N_valid_pairs != cells$N_possible_pairs)) {
  stop("Product-role scores require one finite test for every pair of available products in each assessed cell.")
}
stopifnot(all(cells$N_valid_pairs >= MIN_VALID_PAIRS))

# Count both endpoints of each pair, excluding self-matches. Aggregate first to
# avoid materialising a doubled global pair table.
counts_x <- pairs[, .(N_peer_comparisons = .N,
  N_product_matches = sum(KS_test_p > match_p_threshold)), .(lon, lat, dataset = dataset.x)]
counts_y <- pairs[, .(N_peer_comparisons = .N,
  N_product_matches = sum(KS_test_p > match_p_threshold)), .(lon, lat, dataset = dataset.y)]
product_counts <- rbindlist(list(counts_x, counts_y))[, .(
  N_peer_comparisons = sum(N_peer_comparisons), N_product_matches = sum(N_product_matches)
), .(lon, lat, dataset)]
rm(pairs, counts_x, counts_y)
product_scores <- merge(means[, .(lon, lat, dataset, evap_mean)], product_counts,
  by = c("lon", "lat", "dataset"), all.x = TRUE)
product_scores <- merge(product_scores, cells, by = c("lon", "lat"), all.x = TRUE)
stopifnot(!anyNA(product_scores$N_peer_comparisons),
  all(product_scores$N_peer_comparisons == product_scores$N_products - 1L))
product_scores[, product_match_ratio_pct := 100 * N_product_matches / N_peer_comparisons]

# The cell reference is the arithmetic mean across individual product scores.
cell_matches <- product_scores[, .(
  total_product_matches = sum(N_product_matches),
  mean_product_matches = mean(N_product_matches),
  mean_product_match_ratio_pct = mean(product_match_ratio_pct)
), .(lon, lat)]
cells <- merge(cells, cell_matches, by = c("lon", "lat"), all.x = TRUE)
stopifnot(all(cells$total_product_matches == 2L * cells$N_matching_pairs))
cells[, pair_match_ratio_pct := 100 * N_matching_pairs / N_valid_pairs]
stopifnot(all(abs(cells$mean_product_match_ratio_pct - cells$pair_match_ratio_pct) < 1e-10))
comparison <- merge(cells, existing[, .(lon, lat, existing_match_ratio_pct = 100 * index,
  existing_matches = matches, existing_counts = counts)], by = c("lon", "lat"), all = TRUE)
stopifnot(!anyNA(comparison$N_products), !anyNA(comparison$existing_match_ratio_pct),
  all(comparison$N_matching_pairs == comparison$existing_matches),
  all(comparison$N_valid_pairs == comparison$existing_counts),
  all(abs(comparison$mean_product_match_ratio_pct - comparison$existing_match_ratio_pct) < 1e-10))
rm(comparison)
product_scores <- merge(product_scores, cell_matches, by = c("lon", "lat"), all.x = TRUE)

# Exactly five separate binary fields, with the agreed inclusive boundaries.
product_scores[, `:=`(
  score_mean_below_q25 = as.integer(evap_mean < mean_et_q25),
  score_mean_above_q75 = as.integer(evap_mean > mean_et_q75),
  score_mean_central = as.integer(evap_mean >= mean_et_q25 & evap_mean <= mean_et_q75),
  # Comparing integer counts avoids floating-point ambiguity for exact equality.
  score_match_below_average = as.integer(N_product_matches * N_products < total_product_matches),
  score_match_at_or_above_average = as.integer(N_product_matches * N_products >= total_product_matches)
)]
stopifnot(all(rowSums(as.matrix(product_scores[, ..score_names][, 1:3])) == 1L),
  all(rowSums(as.matrix(product_scores[, ..score_names][, 4:5])) == 1L))

# Include absent ensemble products explicitly: unavailable is NA, never a zero role.
complete_grid <- cells[, .(dataset = ANALYSIS_DATASETS), .(lon, lat)]
product_scores[, product_present := TRUE]
product_scores <- merge(complete_grid, product_scores, by = c("lon", "lat", "dataset"), all.x = TRUE)
product_scores[is.na(product_present), product_present := FALSE]
# Cell references and area are supplied for absent products as well.
reference_columns <- c("N_products", "area", "mean_et_q25", "mean_et_q75",
  "mean_product_matches", "mean_product_match_ratio_pct")
for (column in reference_columns) {
  product_scores[cells, on = .(lon, lat), (column) := get(paste0("i.", column))]
}
product_columns <- c("lon", "lat", "dataset", "product_present", "area", "N_products",
  "evap_mean", "mean_et_q25", "mean_et_q75", "N_peer_comparisons", "N_product_matches",
  "product_match_ratio_pct", "mean_product_matches", "mean_product_match_ratio_pct", score_names)
product_scores <- product_scores[, ..product_columns]
setorder(product_scores, lon, lat, dataset)
setorder(cells, lon, lat)

# Export full numeric references alongside the five binary scores --------------
settings <- list(products = ANALYSIS_DATASETS, min_products = MIN_N_DATASETS,
  period_start = period_start, period_end = period_end, quantile_type = quantile_type,
  quartile_probabilities = quartile_probabilities, quartile_precision = "unrounded product means",
  match_rule = paste0("KS_test_p > ", match_p_threshold), self_matches = FALSE,
  peer_denominator = "number of available products minus one; complete pair comparisons required",
  cell_match_reference = "unweighted arithmetic mean of individual product match ratios",
  percentage_range = c(0, 100), equality = "Q25/Q75 included in central; match equality included in at-or-above",
  missing_product_scores = "NA", topology_reference = "https://doi.org/10.5194/essd-18-8989-2026")
attr(product_scores, "definitions") <- settings
attr(cells, "definitions") <- settings
saveRDS(product_scores, output_product_file)
saveRDS(cells, output_cell_file)
score_definitions <- data.table(score = score_names, condition = c(
  "product mean ET < cell Q25", "product mean ET > cell Q75",
  "cell Q25 <= product mean ET <= cell Q75",
  "product match ratio < mean product match ratio in cell",
  "product match ratio >= mean product match ratio in cell"))
dir.create(PATH_SAVE_PARTITION_EVAP_TABLES, recursive = TRUE, showWarnings = FALSE)
fwrite(score_definitions, file.path(PATH_SAVE_PARTITION_EVAP_TABLES, "grid_product_role_score_definitions.csv"))
message("Saved five binary product roles for ", nrow(cells), " cells and ",
  sum(product_scores$product_present), " observed product-cell combinations; ",
  sum(!product_scores$product_present), " absent product-cell combinations retained as NA.")
