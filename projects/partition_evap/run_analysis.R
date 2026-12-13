# Full analysis rerun from cleaned annual data ----
# Run from the repository root with Rscript or source(). Every stage runs.
library(data.table)
source("source/partition_evap_analysis.R")
source("projects/partition_evap/00_initialize.R")
source("source/mask_paths.R")

# Explicit scopes: full rerun, basin/environment models, manuscript summaries, or climate.
args <- commandArgs(trailingOnly = TRUE)
run_scope <- if (length(args)) args[1] else "all"
stopifnot(run_scope %in% c("all", "basin-environments", "figure-summaries", "climate"))

# Preflight before starting expensive calculations ----
required_packages <- c("data.table", "lubridate", "sf", "gtools", "ggplot2", "ragg", "rpart")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                              quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing_packages)) stop("Missing R packages: ", paste(missing_packages, collapse = ", "))
annual_inputs <- if (identical(RUN_LOCATION, "local")) {
  input_datasets <- fifelse(ANALYSIS_DATASETS == "synthesizedet", "etsynthesis", ANALYSIS_DATASETS)
  file.path(PATH_SAVE_PARTITION_EVAP_INPUT, "datasets_rds", paste0(input_datasets, ".rds"))
} else file.path(PATH_SAVE_PARTITION_EVAP_INPUT, "evap_datasets_clean.rds")
required_inputs <- c(
  annual_inputs,
  "projects/partition_evap/figures_manuscript/figure1_locations.csv",
  "projects/partition_evap/figures_manuscript/basin_examples.csv",
  file.path(PATH_SAVE, "misc/masks_global_IPCC.rds"),
  file.path(PATH_MASKS_MA_BASINS, "ETwb_56_ma_et_al.csv")
)
if (run_scope == "basin-environments") {
  required_inputs <- c(file.path(PATH_SAVE_PARTITION_EVAP, c(
    "basin_product_pair_summary.rds", "basin_pair_product_status.rds",
    "ma_basins_spatial.rds", "dataset_agreement_grid_wise.rds")),
    file.path(PATH_SAVE, "misc", "masks_global_IPCC.rds"))
}
if (run_scope == "figure-summaries") required_inputs <- file.path(PATH_SAVE_PARTITION_EVAP, c(
  "dataset_agreement_grid_wise.rds", "figure1_timeseries.rds", "figure1_selected_locations.rds",
  "magnitude_agreement_scale_transfer.rds", "ma_basins_comparison.rds", "ma_basins_spatial.rds",
  "product_pair_difference_gridwise.rds", "basin_compensating_pairs_by_gap.rds"))
if (run_scope == "climate") required_inputs <- c(
  file.path(PATH_SAVE, "misc", "masks_global_IPCC.rds"),
  file.path(PATH_SAVE_PARTITION_EVAP, c("evap_ensemble_stats.rds",
    "evap_datasets_grid_mean.rds", "evap_datasets_clean.rds",
    "distribution_agreement_index_gridwise.rds", "anomaly_distribution_agreement_index_gridwise.rds",
    "figure1_timeseries.rds", "figure1_selected_locations.rds",
    "retained_pair_consistency_summary.rds", "retained_pair_consistency_pairs.rds")),
  file.path(PATH_SAVE_PARTITION_EVAP, paste0("magnitude_agreement_", c(1, 2, 4, 8), "deg.rds")),
  file.path(PATH_SAVE_PARTITION_EVAP, paste0("distribution_agreement_", c(1, 2, 4, 8), "deg.rds"))
)
required_inputs <- c(required_inputs, Sys.getenv("ITHACA_BASIN_GROUPS", unset = file.path(
  "projects", "partition_evap", "figures_manuscript", "basin_environment_groups.csv")))
missing_inputs <- required_inputs[!file.exists(path.expand(required_inputs))]
if (length(missing_inputs)) stop("Missing prepared inputs:\n", paste(missing_inputs, collapse = "\n"))
if (run_scope == "all" && !length(list.files(PATH_MASKS_MA_BASINS, pattern = "Boundary_56[.]shp$"))) {
  stop("Missing Ma basin boundary shapefile in ", PATH_MASKS_MA_BASINS)
}
steps <- c(
  "00_prepare_inputs.R",
  "01_grid_magnitude.R",
  "02_grid_classes_and_masks.R",
  "03_grid_distribution.R",
  "04_grid_centered_distribution.R",
  "05_joint_grid_agreement.R",
  "06a_landcover_summaries.R",
  "06b_evaporation_summaries.R",
  "06c_biome_summaries.R",
  "06d_ipcc_summaries.R",
  "06e_elevation_summaries.R",
  "07_annual_environment_and_basin_estimates.R",
  "08_pair_distribution_area_fractions.R",
  "09_scale_magnitude.R",
  "10_scale_annual_estimates.R",
  "11a_scale_distribution_1deg.R",
  "11b_scale_distribution_2deg.R",
  "11c_scale_distribution_4deg.R",
  "11d_scale_distribution_8deg.R",
  "12_scale_distribution_classes.R",
  "13_scale_magnitude_classes.R",
  "14_basin_agreement_area_fractions.R",
  "15_basin_distribution.R",
  "16_basin_water_balance_comparison.R",
  "17_grid_pair_differences.R",
  "18_basin_pair_summaries.R",
  "19_select_compensating_pairs.R",
  "20_methods_figure_inputs.R",
  "21_retained_pair_consistency.R",
  "22_basin_environmental_composition.R",
  "23_environmental_kmeans.R",
  "24_environmental_regression_trees.R",
  "25_environmental_regression_trees_deeper.R",
  "26_grid_product_roles.R",
  "27_global_product_role_fractions.R",
  "28_product_water_balance_frequency.R",
  "29_global_agreement_summaries.R",
  "30_scale_agreement_summaries.R",
  "31_basin_summary_tables.R",
  "32_basin_pair_map_inputs.R",
  "33_water_balance_regressions.R"
)
if (run_scope == "basin-environments") steps <- steps[grepl("^(21|22|23|24|25)_", steps)]
if (run_scope == "figure-summaries") steps <- steps[grepl("^(14|18|29|30|31|32|33)_", steps)]
if (run_scope == "climate") steps <- steps[grepl("^(02|05|07|09|22|29|30)_", steps)]
step_files <- file.path("projects/partition_evap/analysis", steps)
stopifnot(all(file.exists(step_files)))
# Parse all stages first so a syntax error cannot waste an overnight run.
invisible(lapply(step_files, parse))
run_started <- format(Sys.time(), "%Y%m%d_%H%M%S")
log_file <- file.path(PATH_SAVE_PARTITION_EVAP, paste0("run_analysis_", run_scope, "_", run_started, ".csv"))
progress <- data.table(step = steps, status = "pending", started = NA_character_,
                       finished = NA_character_, seconds = NA_real_, error = NA_character_)
saveRDS(list(analysis = ANALYSIS_NAME, scope = run_scope, products = ANALYSIS_DATASETS,
  excluded = EXCLUDED_DATASETS, min_products = MIN_N_DATASETS,
  min_valid_pairs = MIN_VALID_PAIRS, period_start = period_start, period_end = period_end,
  input_files = file.info(path.expand(required_inputs))[, c("size", "mtime")],
  session = sessionInfo()), file.path(PATH_SAVE_PARTITION_EVAP, if (run_scope == "all") "analysis_run_settings.rds" else paste0(run_scope, "_run_settings.rds")))
for (i in seq_along(step_files)) {
  message("Stage ", i, "/", length(step_files), ": ", steps[i])
  stage_started <- Sys.time()
  progress[i, `:=`(status = "running", started = as.character(stage_started))]
  fwrite(progress, log_file)
  tryCatch({
    stage_env <- new.env(parent = globalenv())
    sys.source(step_files[i], envir = stage_env)
    progress[i, `:=`(status = "complete", finished = as.character(Sys.time()),
                     seconds = as.numeric(difftime(Sys.time(), stage_started, units = "secs")))]
    rm(stage_env)
    invisible(gc())
  }, error = function(e) {
    progress[i, `:=`(status = "failed", finished = as.character(Sys.time()),
                     error = conditionMessage(e))]
    fwrite(progress, log_file)
    stop("Analysis stopped at ", steps[i], ": ", conditionMessage(e), call. = FALSE)
  })
  fwrite(progress, log_file)
}
message("Analysis complete (", run_scope, "). Outputs: ", PATH_SAVE_PARTITION_EVAP)
message("Figures are separate: source('projects/partition_evap/figures_manuscript/run_figures.R')")
