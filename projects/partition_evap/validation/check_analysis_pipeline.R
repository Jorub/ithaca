# Offline end-to-end check with synthetic inputs; no production data are read.
library(data.table)
library(sf)
library(ggplot2)

root <- Sys.getenv("ITHACA_REPO_ROOT", ".")
analysis_root <- file.path(root, "projects/partition_evap/analysis")
steps <- sort(list.files(analysis_root, pattern = "[.]R$", full.names = TRUE))
stopifnot(length(steps) == 41)
invisible(lapply(steps, parse))
settings_file <- file.path(root, "projects/partition_evap/analysis_settings.R")
env <- new.env(parent = globalenv())
sys.source(settings_file, env)
stopifnot(length(env$ANALYSIS_DATASETS) == 13, env$MIN_N_DATASETS == 12,
          env$MIN_VALID_PAIRS == 66, !"etmonitor" %in% env$ANALYSIS_DATASETS)
# The original numerical stages execute on small fixtures; orchestration covers all stages.
# The preliminary models require the full basin sample and are checked in the actual rerun.
env$source <- function(...) invisible(NULL)
sys.source(file.path(root, "source/partition_evap_statistics.R"), env)
# Test orchestration, paired inputs and recomputation independently of the KS
# numerical library. Production scripts call the unchanged stats::ks.test.
ks_calls <- 0L
env$ks.test <- function(x, y) {
  ks_calls <<- ks_calls + 1L
  list(p.value = if (max(abs(x - y)) < 1e-8) 1 else .01)
}
env$RUN_LOCATION <- "server"
env$M2_TO_KM2 <- 1e-6; env$MM_TO_KM <- 1e-6
env$period_start <- as.Date("2000-01-01"); env$period_end <- as.Date("2019-12-31")
env$period_months <- 240
env$global_area_evap <- 1e15
for (scale in c(1, 2, 4, 8)) env[[paste0("min_", scale, "_deg_N")]] <- 0
# Evaluate only the production weighted-median definition.
for (definition in parse(file.path(root, "source/partition_evap.R"))) {
  if (is.call(definition) && identical(definition[[1]], as.name("<-")) &&
      identical(definition[[2]], as.name("weighted_median"))) eval(definition, env)
}
env$EVAP_DATASETS_REMOTE <- c("bess", "etmonitor", "gleam", "mod16a")
env$EVAP_DATASETS_REANAL <- c("era5-land", "jra55", "merra2")
env$EVAP_DATASETS_HYDROL <- c("fldas", "gldas-clsm", "gldas-noah", "gldas-vic", "terraclimate")
env$EVAP_DATASETS_ENSEMB <- c("camele", "synthesizedet")

scratch <- tempfile("analysis_synthetic_"); dir.create(scratch)
scratch <- normalizePath(scratch)
input_dir <- file.path(scratch, "input"); output_dir <- file.path(scratch, "output")
dir.create(input_dir); dir.create(output_dir)
env$PATH_SAVE <- scratch
env$PATH_SAVE_PARTITION_EVAP_INPUT <- paste0(input_dir, "/")
env$PATH_SAVE_PARTITION_EVAP <- paste0(output_dir, "/")
env$PATH_SAVE_PARTITION_EVAP_TABLES <- paste0(output_dir, "/tables/")
env$PATH_SAVE_PARTITION_EVAP_FIGURES <- paste0(output_dir, "/figures/")
env$PATH_MASK <- paste0(input_dir, "/")
env$PATH_MASKS_MA_BASINS <- input_dir
dir.create(env$PATH_SAVE_PARTITION_EVAP_TABLES)

annual <- CJ(cell = 1:15, dataset = env$ALL_ANALYSIS_DATASETS, year = 2000:2019)
annual[, product_index := match(dataset, env$ALL_ANALYSIS_DATASETS)]
annual[, `:=`(lon = .125 + (cell - 1) * .25, lat = .125,
  evap = 50 + 50 * product_index + cell * 20 + (year - 2000) * .8, area = 1e12)]
annual <- annual[!(cell == 14 & dataset == "bess") &
                   !(cell == 15 & dataset %in% c("bess", "camele"))]
annual[, c("cell", "product_index") := NULL]
input_annual <- copy(annual)
masks <- unique(annual[, .(lon, lat)])
masks[, `:=`(land_cover_short_class = rep(c("Forests", "Crop"), length.out = .N),
              biome_short_class = "Forests", IPCC_ref_region = "CAF", elev_class = "0-100",
              KG_class_1 = "Tropical", KG_beck = "Af", KG_beck_v2 = "BSh",
              ma_basin = rep(c("20", "29", "56"), length.out = .N), ocean = "no")]
locations <- masks[1:4, .(lon, lat, example_label = c("M1", "M2", "D1", "D2"),
                          selection_type = c("magnitude", "magnitude", "distribution", "distribution"))]
env$fread <- function(input, ...) {
  if (basename(input) == "figure1_locations.csv") return(copy(locations))
  data.table::fread(input, ...)
}
ids <- c("20", "29", "56")
polygons <- lapply(seq_along(ids), function(i) st_polygon(list(matrix(
  c(i, 0, i + .5, 0, i + .5, .5, i, .5, i, 0), ncol = 2, byrow = TRUE))))
basins <- st_sf(BasinID = ids, Name = c("California", "Danube", "Swan"),
                 geometry = st_sfc(polygons, crs = 4326))
wb <- data.frame(Year = 1983:2016, ET_20 = 550, ET_29 = 570, ET_56 = 590)
store <- list()
env$readRDS <- function(path) {
  path <- gsub("/+", "/", path)
  if (identical(basename(path), "masks_global_IPCC.rds")) return(copy(masks))
  if (identical(path, file.path(input_dir, "evap_datasets_clean.rds"))) return(copy(input_annual))
  if (identical(path, file.path(input_dir, "figure1_selected_locations.rds"))) return(copy(locations))
  object <- store[[basename(path)]]
  if (is.null(object)) stop("Unexpected synthetic input: ", path)
  copy(object)
}
env$saveRDS <- function(object, file, ...) {
  store[[basename(file)]] <<- copy(object)
  invisible(NULL)
}
env$read.table <- function(...) wb
env$read_sf <- function(...) basins
env$list.files <- function(...) "River_Basin_Boundary_56.shp"
for (script in head(steps, 28L)) {
  message("Synthetic stage: ", basename(script))
  sys.source(script, env)
  if (startsWith(basename(script), "05_")) {
    # Deliberately conflicting old/new masks detect accidental use of version 1.
    stopifnot(all(store[["dataset_agreement_grid_wise.rds"]]$KG_beck_v2 == "BSh"),
      !"KG_beck" %in% names(store[["dataset_agreement_grid_wise.rds"]]))
  }
  if (startsWith(basename(script), "07_")) {
    stopifnot(setequal(as.character(store[["interannual_variance_KG.rds"]]$KG_class_1),
      c("B", "Global")))
  }
  if (startsWith(basename(script), "00_")) {
    prepared <- store[["evap_datasets_clean.rds"]]
    stopifnot(!any(prepared$dataset %in% "etmonitor"),
              uniqueN(prepared$lon) == 14, !max(annual$lon) %in% prepared$lon,
              all(prepared[, uniqueN(dataset), .(lon, lat)]$V1 >= 12))
  }
}
stopifnot(ks_calls > 0L)
for (file in c("ks_test_gridwise.rds", "anomaly_ks_test_gridwise.rds",
               paste0("ks_test_gridwise_", c(1,2,4,8), "deg.rds"), "ks_test_ma_basin.rds")) {
  raw <- store[[file]]
  stopifnot(!is.null(raw), nrow(raw) > 0,
            !any(raw$dataset.x == "etmonitor" | raw$dataset.y == "etmonitor"))
  pair_count <- uniqueN(raw[, .(dataset.x, dataset.y)])
  stopifnot(pair_count == choose(13, 2))
}
index <- store[["distribution_agreement_index_gridwise.rds"]]
stopifnot(nrow(index) == 14, all(index$counts >= 66), any(index$counts == 66),
          any(index$index == 0),
          all(store[["anomaly_distribution_agreement_index_gridwise.rds"]]$index == 1),
          !anyDuplicated(store[["magnitude_agreement_scale_transfer.rds"]][, .(lon, lat)]))
means <- store[["evap_datasets_grid_mean.rds"]]
pairs <- store[["product_pair_difference_gridwise.rds"]]
stopifnot(isTRUE(all.equal(pairs$sym_rel_diff,
  abs(pairs$evap_mean.x - pairs$evap_mean.y) / ((pairs$evap_mean.x + pairs$evap_mean.y) / 2))),
  setequal(unique(means$dataset), env$ANALYSIS_DATASETS),
  !any(store[["basin_pair_product_status.rds"]]$dataset == "etmonitor"))
# Low-coverage extremes must not influence coarse class thresholds.
class_env <- new.env(parent = env)
class_fine <- data.table(cell = rep(1:8, c(rep(6, 6), 1, 1)))
class_values <- c(.1, .2, .3, .4, .5, .6, 0, 100)
class_inputs <- list()
for (scale in c(1, 2, 4, 8)) {
  coords <- paste0("deg_", scale, c("_lon", "_lat"))
  metric <- paste0("sIQR_", scale, "deg")
  class_fine[, (coords[1]) := cell]
  class_fine[, (coords[2]) := 0]
  class_fine[, (metric) := class_values[cell]]
  class_inputs[[paste0("distribution_agreement_index_gridwise_", scale, "deg.rds")]] <-
    unique(class_fine[, c(coords, metric), with = FALSE])
  setnames(class_inputs[[paste0("distribution_agreement_index_gridwise_", scale, "deg.rds")]],
    metric, "index")
  class_inputs[[paste0("distribution_agreement_index_gridwise_", scale, "deg.rds")]][
    , `:=`(index = pmin(index, 1), counts = 78L)]
  class_env[[paste0("min_", scale, "_deg_N")]] <- 3L
}
class_inputs[["magnitude_agreement_scale_transfer.rds"]] <- class_fine
class_outputs <- list()
class_env$readRDS <- function(path) copy(class_inputs[[basename(path)]])
class_env$saveRDS <- function(object, file, ...) {
  class_outputs[[basename(file)]] <<- copy(object)
  invisible(NULL)
}
for (script in c("12_scale_distribution_classes.R", "13_scale_magnitude_classes.R")) {
  sys.source(file.path(analysis_root, script), class_env)
}
for (object in class_outputs) {
  stopifnot(nrow(object) == 6L, all(object$N_fine == 6L),
    isTRUE(all.equal(as.numeric(attr(object, "thresholds")), c(.15, .25, .45, .55))))
}
stopifnot(length(class_outputs) == 8L)

# Order of the runner is explicit and contains all stages exactly once.
runner <- readLines(file.path(root, "projects/partition_evap/run_analysis.R"))
for (step in basename(steps)) stopifnot(sum(grepl(paste0('"', step, '"'), runner, fixed = TRUE)) == 1)
# Exercise runner orchestration and its failure log without executing analysis.
dir.create(file.path(scratch, "misc"))
file.create(file.path(input_dir, c("evap_datasets_clean.rds", "figure1_selected_locations.rds",
                                 "ETwb_56_ma_et_al.csv", "River_Basin_Boundary_56.shp")))
file.create(file.path(scratch, "misc", "masks_global_IPCC.rds"))
runner_file <- file.path(root, "projects/partition_evap/run_analysis.R")
for (fail_at in c(0L, 3L)) {
  runner_env <- new.env(parent = env)
  executed <- character()
  runner_env$sys.source <- function(file, envir) {
    executed <<- c(executed, basename(file))
    if (fail_at > 0L && length(executed) == fail_at) stop("synthetic stage failure")
    invisible(NULL)
  }
  result <- tryCatch({sys.source(runner_file, runner_env); NULL}, error = identity)
  if (fail_at == 0L) {
    stopifnot(is.null(result), length(executed) == length(steps),
              all(runner_env$progress$status == "complete"))
  } else {
    stopifnot(inherits(result, "error"), length(executed) == fail_at,
              runner_env$progress$status[fail_at] == "failed",
              all(runner_env$progress$status[-seq_len(fail_at)] == "pending"),
              file.exists(runner_env$log_file))
  }
}
unlink(scratch, recursive = TRUE)
cat("The original 28 numerical stages passed on synthetic inputs, and all 41 stages passed runner orchestration. All 78 remaining pairs were recomputed at fine, coarse and basin scales using a deterministic KS test double.\n")
