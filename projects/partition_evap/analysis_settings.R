# Settings shared by analysis and manuscript figures ----
ANALYSIS_NAME <- "without_etmonitor"
EXCLUDED_DATASETS <- "etmonitor"
MAX_MISSING_DATASETS <- 1L
ALL_ANALYSIS_DATASETS <- c("bess", "camele", "era5-land", "etmonitor", "synthesizedet",
  "fldas", "gldas-clsm", "gldas-noah", "gldas-vic", "gleam", "jra55", "merra2",
  "mod16a", "terraclimate")
ANALYSIS_DATASETS <- setdiff(ALL_ANALYSIS_DATASETS, EXCLUDED_DATASETS)
n_datasets_2000_2019 <- length(ANALYSIS_DATASETS)
MIN_N_DATASETS <- n_datasets_2000_2019 - MAX_MISSING_DATASETS
MIN_VALID_PAIRS <- choose(MIN_N_DATASETS, 2)
stopifnot(n_datasets_2000_2019 >= 2, MIN_N_DATASETS >= 2,
          MIN_N_DATASETS <= n_datasets_2000_2019,
          !anyDuplicated(ANALYSIS_DATASETS))
