# Recalculate all pairwise distribution tests ----
library(data.table)
source("source/partition_evap_analysis.R")

data <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "evap_datasets_clean_aggregated_2deg.rds")))
data <- data[N_2deg > min_2_deg_N]
data[, dataset := as.character(dataset)]
stopifnot(!anyDuplicated(data[, c("deg_2_lon", "deg_2_lat", "year", "dataset"), with = FALSE]),
          !any(data$dataset %in% EXCLUDED_DATASETS))
dataset_list <- sort(unique(data$dataset))
n_datasets <- length(dataset_list)
stopifnot(n_datasets >= 2)
pair_results <- vector("list", choose(n_datasets, 2))
pair_index <- 0L
for (i in seq_len(n_datasets - 1L)) {
  dummy1 <- data[dataset == dataset_list[i], c("deg_2_lon", "deg_2_lat", "year", "evap_2deg"), with = FALSE]
  for (j in seq.int(i + 1L, n_datasets)) {
    pair_index <- pair_index + 1L
    message("Pair ", pair_index, "/", choose(n_datasets, 2), ": ",
            dataset_list[i], " vs ", dataset_list[j])
    dummy2 <- data[dataset == dataset_list[j], c("deg_2_lon", "deg_2_lat", "year", "evap_2deg"), with = FALSE]
    dummy_data <- merge(dummy1, dummy2, by = c("deg_2_lon", "deg_2_lat", "year"), sort = FALSE)
    if (!nrow(dummy_data)) next
    dummy_result <- dummy_data[, .(KS_test_p = ks_pair_pvalue(evap_2deg.x, evap_2deg.y)), .(deg_2_lon, deg_2_lat)]
    dummy_result[, `:=`(dataset.x = dataset_list[i], dataset.y = dataset_list[j])]
    pair_results[[pair_index]] <- dummy_result
  }
}
data_out <- rbindlist(pair_results, use.names = TRUE)
stopifnot(nrow(data_out) > 0, any(is.finite(data_out$KS_test_p)))
saveRDS(data_out, file.path(PATH_SAVE_PARTITION_EVAP, "ks_test_gridwise_2deg.rds"))
# A valid zero match ratio is retained. Coverage follows the selected ensemble.
agreement <- data_out[, .(
  counts = sum(is.finite(KS_test_p)),
  matches = sum(is.finite(KS_test_p) & KS_test_p > 0.05, na.rm = TRUE)
), .(deg_2_lon, deg_2_lat)]
agreement <- agreement[counts >= MIN_VALID_PAIRS]
agreement[, index := matches / counts]
saveRDS(agreement, file.path(PATH_SAVE_PARTITION_EVAP, "distribution_agreement_index_gridwise_2deg.rds"))
