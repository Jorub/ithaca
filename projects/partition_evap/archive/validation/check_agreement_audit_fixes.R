# Run from the repository root; use synthetic inputs only.
library(data.table)

project_root <- normalizePath(".")
project <- "projects/partition_evap"

run_scale_fixture <- function(products, grid) {
  env <- new.env()
  env$PATH_SAVE_PARTITION_EVAP <- "fixture/"
  env$source <- function(...) invisible(NULL)
  env$readRDS <- function(file) {
    if (basename(file) == "dataset_agreement_grid_wise.rds") return(copy(grid))
    if (basename(file) == "evap_datasets_grid_mean.rds") return(copy(products))
    stop("Unexpected input: ", file)
  }
  env$saveRDS <- function(object, file) env$result <- copy(object)
  sys.source(file.path(project_root, project, "13a_agreement_scaling.R"), env)
  stopifnot(nrow(env$result) == nrow(grid),
            !anyDuplicated(env$result[, .(lon, lat)]))
  env$result
}

grid <- data.table(lon = c(.125, .375, 1.125, 1.375), lat = .125,
                   area = c(1, 3, 2, 2), std_quant_range = .2)
products <- CJ(lon = grid$lon, dataset = paste0("p", 1:14))
products <- merge(products, grid[, .(lon, lat, area)], by = "lon")
products[, evap_mean := as.integer(sub("p", "", dataset)) * 100]
products <- products[!(dataset == "p14" & lon == .375)]
result <- run_scale_fixture(products, grid)
for (scale in c(1, 2, 4, 8)) {
  stopifnot(all(abs(result[[paste0("IQR_", scale, "deg")]] - 650) < 1e-12),
            all(abs(result[[paste0("sIQR_", scale, "deg")]] - 650 / 750) < 1e-12))
}
cat("PASS: quartiles count products once at all four scales, including unequal coverage\n")

products <- rbind(
  data.table(lon = grid$lon, dataset = "a", evap_mean = c(100, 300, 500, 900)),
  data.table(lon = grid$lon, dataset = "b", evap_mean = c(200, 400, 800, 1000))
)
products <- merge(products, grid[, .(lon, lat, area)], by = "lon")
result <- run_scale_fixture(products, grid)
stopifnot(all(abs(result[lon < 1, sIQR_1deg] - 50 / 300) < 1e-12),
          all(abs(result[lon > 1, sIQR_1deg] - 100 / 800) < 1e-12))
for (scale in c(2, 4, 8)) {
  stopifnot(all(abs(result[[paste0("sIQR_", scale, "deg")]] - 75 / 550) < 1e-12))
}
cat("PASS: area-weighted product means and fine-grid rejoins retain expected values\n")

summarisers <- c(
  "07a_distribution_agreement_global.R", "07d_anomaly_distribution_agreement_global.R",
  "13d_agreement_scaling_distribution_testing_8deg.R",
  "13e_agreement_scaling_distribution_testing_4deg.R",
  "13f_agreement_scaling_distribution_testing_2deg.R",
  "13g_agreement_scaling_distribution_testing_1deg.R",
  "14a_calculate_distribution_agreement_ma_basins.R"
)
for (filename in summarisers) {
  env <- new.env()
  env$data_out <- rbindlist(list(
    data.table(id = 1L, KS_test_p = rep(.01, 78)),
    data.table(id = 2L, KS_test_p = rep(.5, 78)),
    data.table(id = 3L, KS_test_p = c(rep(.5, 77), NA_real_)),
    data.table(id = 4L, KS_test_p = c(rep(.01, 78), rep(NA_real_, 5))),
    data.table(id = 5L, KS_test_p = c(rep(.5, 39), rep(.05, 39)))
  ))
  env$data_out[, `:=`(lon = id, lat = 0, ma_basin = as.character(id))]
  for (scale in c(1, 2, 4, 8)) {
    env$data_out[, (paste0("deg_", scale, "_lon")) := id]
    env$data_out[, (paste0("deg_", scale, "_lat")) := 0]
  }
  expressions <- parse(file.path(project_root, project, filename))
  for (expr in expressions) {
    code <- paste(deparse(expr), collapse = " ")
    if (startsWith(code, "agreement <-") || startsWith(code, "agreement[,")) {
      eval(expr, env)
    }
  }
  key <- if (startsWith(filename, "14a")) "ma_basin" else
    if (grepl("13[d-g]", filename)) grep("^deg_[1248]_lon$", names(env$agreement), value = TRUE) else "lon"
  ids <- as.integer(env$agreement[[key]])
  stopifnot(identical(sort(ids), c(1L, 2L, 4L, 5L)),
            all(env$agreement$counts == 78),
            env$agreement$index[ids == 1] == 0,
            env$agreement$index[ids == 2] == 1,
            env$agreement$index[ids == 4] == 0,
            env$agreement$index[ids == 5] == .5)
}
cat("PASS: all seven KS summaries retain zeros, exclude invalid tests and enforce coverage\n")

values <- c(rep(100, 5), rep(200, 6), rep(1000, 3))
env <- new.env()
env$basin_product_means <- data.table(ma_basin = "45", agreement_mean_et = values)
expressions <- parse(file.path(project_root, project, "figures/figure5_c_water_basin_comparison.R"))
for (expr in expressions) {
  if (startsWith(paste(deparse(expr), collapse = " "), "basin_magnitude <-")) eval(expr, env)
}
stopifnot(env$basin_magnitude$sIQR == IQR(values) / median(values))

env$data_mean <- data.table(ma_basin = "45", mean_evap = values, continent = "Asia")
expressions <- parse(file.path(project_root, project, "figures/figure5_a_prep_water_basin_comparison.R"))
for (expr in expressions) {
  code <- paste(deparse(expr), collapse = " ")
  if (startsWith(code, "data_stats <- data_mean[") ||
      startsWith(code, "data_stats[, `:=`(IQR,") ||
      startsWith(code, "data_stats[, `:=`(sIQR,")) eval(expr, env)
}
stopifnot(env$data_stats$sIQR == IQR(values) / median(values))
cat("PASS: both basin sIQR calculations use the ensemble median\n")

env <- new.env()
env$figure1_timeseries <- data.table(lon = 1, lat = 1, dataset = rep(letters[1:14], each = 2),
                                   example_label = "M1", evap = rep(values, each = 2))
env$agreement_merge <- data.table(lon = 1, lat = 1, quant_range = IQR(values),
                                  ens_mean_mean = mean(values), std_quant_range = .5)
expressions <- parse(file.path(project_root, project, "figures/figure1_methods.R"))
for (expr in expressions) {
  code <- paste(deparse(expr), collapse = " ")
  if (startsWith(code, "magnitude_product_means <-") ||
      startsWith(code, "magnitude_medians <-") ||
      startsWith(code, "agreement_merge <- merge(") ||
      startsWith(code, "agreement_merge[, `:=`(annotation,")) eval(expr, env)
}
stopifnot(grepl("median ET = 200", env$agreement_merge$annotation, fixed = TRUE))
formula <- "sIQR == frac(IQR, median(ET[plain(ensemble)]))"
pdf(file.path(tempdir(), "ithaca_audit_formula.pdf"))
plot.new()
text(.5, .5, labels = parse(text = formula))
dev.off()
cat("PASS: methods annotation uses the median and the revised formula renders\n")

files <- file.path(project_root, project, c(
  "13a_agreement_scaling.R", summarisers,
  "figures/figure5_a_prep_water_basin_comparison.R",
  "figures/figure5_c_water_basin_comparison.R", "figures/figure1_methods.R"
))
for (file in files) invisible(parse(file))
cat("PASS:", length(files), "changed R scripts parse; no production data or outputs used\n")
