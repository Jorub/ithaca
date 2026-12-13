# Prepare the selected ensemble from existing cleaned annual data ----
library(data.table)
source("source/partition_evap_analysis.R")
source("source/geo_functions.R")

# Local runs start from the downloaded annual product tables. Server runs use
# the original combined prepared input. Both routes recalculate all results.
if (identical(RUN_LOCATION, "local")) {
  input_datasets <- fifelse(ANALYSIS_DATASETS == "synthesizedet", "etsynthesis", ANALYSIS_DATASETS)
  input_files <- file.path(PATH_SAVE_PARTITION_EVAP_INPUT, "datasets_rds",
                           paste0(input_datasets, ".rds"))
  stopifnot(all(file.exists(input_files)))
  expected_years <- seq(lubridate::year(period_start), lubridate::year(period_end))
  # Inspect one product at a time before combining, to limit local memory use.
  coverage_parts <- vector("list", length(input_files))
  for (i in seq_along(input_files)) {
    message("Inspecting annual input: ", ANALYSIS_DATASETS[i])
    product <- as.data.table(readRDS(input_files[i]))
    product[, year := as.integer(as.character(year))]
    product <- product[year %in% expected_years & is.finite(evap)]
    stopifnot(!anyDuplicated(product[, .(lon, lat, year)]))
    coverage_parts[[i]] <- product[, .(complete = .N == length(expected_years) &&
      setequal(year, expected_years)), .(lon, lat)][complete == TRUE, .(lon, lat)]
    rm(product)
    invisible(gc())
  }
  complete_coverage <- rbindlist(coverage_parts)[, .(data_count = .N), .(lon, lat)]
  eligible <- complete_coverage[data_count >= MIN_N_DATASETS, .(lon, lat)]
  stopifnot(nrow(eligible) > 0)
  cell_area <- grid_area(copy(eligible))
  input_parts <- vector("list", length(input_files))
  for (i in seq_along(input_files)) {
    message("Preparing annual input: ", ANALYSIS_DATASETS[i])
    product <- as.data.table(readRDS(input_files[i]))
    product[, year := as.integer(as.character(year))]
    product <- product[year %in% expected_years & is.finite(evap)]
    product <- product[coverage_parts[[i]], on = .(lon, lat), nomatch = 0]
    product <- product[eligible, on = .(lon, lat), nomatch = 0]
    product[, dataset := ANALYSIS_DATASETS[i]]
    input_parts[[i]] <- product[cell_area, on = .(lon, lat), nomatch = 0]
    rm(product)
    invisible(gc())
  }
  evap <- rbindlist(input_parts, use.names = TRUE)
  rm(input_parts, coverage_parts, complete_coverage, eligible, cell_area)
  invisible(gc())
} else {
  evap <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP_INPUT,
                                         "evap_datasets_clean.rds")))
}
evap[, dataset := as.character(dataset)]
evap[dataset == "etsynthesis", dataset := "synthesizedet"]
evap[, year := as.integer(as.character(year))]
evap <- evap[dataset %in% ANALYSIS_DATASETS &
               year %in% seq(lubridate::year(period_start), lubridate::year(period_end))]
stopifnot(setequal(unique(evap$dataset), ANALYSIS_DATASETS),
          !anyDuplicated(evap[, .(lon, lat, dataset, year)]),
          all(is.finite(evap$evap)), all(is.finite(evap$area) & evap$area > 0))
# Keep the original complete annual-series requirement for each product/cell.
expected_years <- seq(lubridate::year(period_start), lubridate::year(period_end))
evap[, complete_years := .N == length(expected_years) && setequal(year, expected_years),
       .(lon, lat, dataset)]
evap <- evap[complete_years == TRUE]
evap[, complete_years := NULL]
coverage <- unique(evap[, .(lon, lat, dataset)])[, .(data_count = .N), .(lon, lat)]
keep <- coverage[data_count >= MIN_N_DATASETS, .(lon, lat)]
evap <- evap[keep, on = .(lon, lat), nomatch = 0]
stopifnot(nrow(evap) > 0, setequal(unique(evap$dataset), ANALYSIS_DATASETS))
evap[, evap_volume := evap * area * M2_TO_KM2 * MM_TO_KM]
# Recalculate product means, variability and global annual means from this input.
grid_mean <- evap[, .(evap_mean = mean(evap), evap_sd = sd(evap), area = first(area)),
                   .(lon, lat, dataset)]
grid_mean[, evap_volume := evap_mean * area * M2_TO_KM2 * MM_TO_KM]
global <- evap[, .(evap_annual_mean = weighted.mean(evap, area), total_area = sum(area)),
                .(dataset, year)]
global[, evap_volume := evap_annual_mean * total_area * M2_TO_KM2 * MM_TO_KM]
saveRDS(evap, file.path(PATH_SAVE_PARTITION_EVAP, "evap_datasets_clean.rds"))
saveRDS(grid_mean, file.path(PATH_SAVE_PARTITION_EVAP, "evap_datasets_grid_mean.rds"))
saveRDS(global, file.path(PATH_SAVE_PARTITION_EVAP, "global_annual_means.rds"))
saveRDS(coverage, file.path(PATH_SAVE_PARTITION_EVAP, "evap_data_count.rds"))
fwrite(global, file.path(PATH_SAVE_PARTITION_EVAP_TABLES, "interannual_variance_global.csv"))
