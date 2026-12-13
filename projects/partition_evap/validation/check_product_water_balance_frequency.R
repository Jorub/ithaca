# Synthetic checks of basin-count frequency, threshold equality and ties -------
library(data.table)
repo <- Sys.getenv("ITHACA_REPO_ROOT", ".")
env <- new.env(parent = globalenv())
env$source <- function(...) invisible(NULL)
env$ANALYSIS_DATASETS <- letters[1:4]
scratch <- tempfile("wb_frequency_checks_")
dir.create(scratch)
env$PATH_SAVE_PARTITION_EVAP <- scratch
env$PATH_SAVE_PARTITION_EVAP_TABLES <- file.path(scratch, "tables")
x <- CJ(dataset = env$ANALYSIS_DATASETS, ma_basin = as.character(1:3))
x <- x[!(dataset == "b" & ma_basin == "3")]
x[, water_balance := 100]
x[dataset %in% c("a", "d"), mean_evap := c(100, 110, 110.001), by = dataset]
x[dataset == "b", mean_evap := c(90, 110)]
x[dataset == "c", mean_evap := c(80, 120, 130)]
x[, retained := abs((mean_evap - water_balance) / water_balance) <= .1]
attr(x, "wb_tolerance") <- .1
saveRDS(x, file.path(scratch, "basin_pair_product_status.rds"))
saveRDS(data.frame(BasinID = as.character(1:3)), file.path(scratch, "ma_basins_spatial.rds"))
sys.source(file.path(repo, "projects/partition_evap/analysis/28_product_water_balance_frequency.R"), env)
y <- readRDS(file.path(scratch, "product_water_balance_frequency.rds"))
stopifnot(nrow(y) == 4L, all(y$N_basins == 3L),
  y[dataset == "b", N_assessed_basins] == 2L, y[dataset == "b", N_unassessed_basins] == 1L,
  y[dataset == "b", basin_frequency_pct] == 100, y[dataset == "b", rank] == 1,
  all(y[dataset %in% c("a", "d"), N_within_10pct] == 2L),
  all(y[dataset %in% c("a", "d"), rank] == 2),
  y[dataset == "c", basin_frequency_pct] == 0, y[dataset == "c", rank] == 4)
cat("Passed: equal basin weighting, inclusive +/-10% boundaries, missing-basin denominators, ranks and ties.\n")
