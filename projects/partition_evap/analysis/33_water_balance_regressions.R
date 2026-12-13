# Agreement and absolute water-balance error: median and pooled regressions ----
library(data.table)
source("source/partition_evap_analysis.R")

# Configuration ----
metric_columns <- c("rel_da_higher", "sIQR", "dist_da_higher", "basin_match_ratio")
metric_labels <- c("rel_high_pct", "sIQR", "dist_high_pct", "basin_match_pct")
prediction_points <- 100L

# Existing basin summaries; one observation per basin and product ----
accuracy <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_accuracy_summary.rds"))
products <- copy(accuracy$products)
medians <- copy(accuracy$basins)
products[, error_pct := 100 * absolute_RE]
medians[, `:=`(dataset = "Ensemble median", error_pct = 100 * absolute_median_RE)]
observations <- rbindlist(list(
  products[, c("ma_basin", "dataset", "error_pct", metric_columns), with = FALSE],
  medians[, c("ma_basin", "dataset", "error_pct", metric_columns), with = FALSE]
))
stopifnot(!anyDuplicated(observations[, .(ma_basin, dataset)]))
observations[, dataset := fifelse(dataset == "Ensemble median", "Ensemble median", "All products")]
observations <- melt(observations, id.vars = c("ma_basin", "dataset", "error_pct"),
  measure.vars = metric_columns, variable.name = "agreement_metric",
  value.name = "agreement_value", variable.factor = FALSE)
observations <- observations[is.finite(error_pct) & is.finite(agreement_value)]
# Use the same percentage or sIQR units as the plotted axes before fitting.
observations[agreement_metric != "sIQR", agreement_value := 100 * agreement_value]

# Fit the ensemble median and all product-basin observations pooled ----
model_keys <- unique(observations[, .(dataset, agreement_metric)])
models <- vector("list", nrow(model_keys))
statistics <- predictions <- vector("list", nrow(model_keys))
for (i in seq_len(nrow(model_keys))) {
  product <- model_keys$dataset[i]
  metric <- model_keys$agreement_metric[i]
  model_data <- observations[dataset == product & agreement_metric == metric]
  stopifnot(nrow(model_data) >= 3L, uniqueN(model_data$agreement_value) > 1L)
  fit <- lm(error_pct ~ agreement_value, data = model_data)
  model_summary <- summary(fit)
  interval <- confint(fit, "agreement_value", level = .95)
  statistics[[i]] <- data.table(dataset = product, agreement_metric = metric,
    n_basins = uniqueN(model_data$ma_basin), n_observations = nrow(model_data), intercept_pp = unname(coef(fit)[1]),
    slope_pp_per_unit = unname(coef(fit)[2]),
    lower_95_pp_per_unit = interval[1], upper_95_pp_per_unit = interval[2],
    predictor_unit = if (metric == "sIQR") "sIQR unit" else "percentage point",
    r_squared = model_summary$r.squared, p_value = model_summary$coefficients[2, 4])
  prediction_data <- data.table(agreement_value = seq(min(model_data$agreement_value),
    max(model_data$agreement_value), length.out = prediction_points))
  prediction_interval <- as.data.table(predict(fit, newdata = prediction_data,
                                               interval = "confidence", level = .95))
  predictions[[i]] <- cbind(data.table(dataset = product, agreement_metric = metric),
                            prediction_data, prediction_interval)
  models[[i]] <- fit
}
statistics <- rbindlist(statistics)
predictions <- rbindlist(predictions)
# Store display coordinates alongside scientific coefficients; plotting does no fitting.
metric_index <- match(predictions$agreement_metric, metric_columns)
predictions[, plot_metric := metric_labels[metric_index]]
predictions[, plot_x := agreement_value]
predictions[, `:=`(plot_fit = fit / 100, plot_lower = lwr / 100, plot_upper = upr / 100)]
statistics[, plot_metric := metric_labels[match(agreement_metric, metric_columns)]]
statistics[, plot_label := sprintf("%s: slope %+.3f; R-squared = %.3f",
  fifelse(dataset == "Ensemble median", "Median", "All products"), slope_pp_per_unit, r_squared)]
plot_labels <- statistics[order(dataset == "All products"),
  .(plot_label = paste(plot_label, collapse = "\n")), plot_metric]
stopifnot(all(is.finite(statistics$slope_pp_per_unit)),
          all(statistics$lower_95_pp_per_unit <= statistics$upper_95_pp_per_unit))
settings <- list(response = "absolute relative water-balance error, in percentage points",
  predictor_units = "percentage points for agreement area and match ratio; native sIQR units",
  confidence_level = .95,
  model = "ordinary least squares, intercept included, separate ensemble-median and pooled-product model per metric",
  independence = "products and basin observations treated as independent")
saveRDS(list(statistics = statistics, predictions = predictions, plot_labels = plot_labels, models = models,
             model_keys = model_keys, settings = settings),
        file.path(PATH_SAVE_PARTITION_EVAP, "water_balance_agreement_regressions.rds"))
dir.create(PATH_SAVE_PARTITION_EVAP_TABLES, recursive = TRUE, showWarnings = FALSE)
fwrite(statistics, file.path(PATH_SAVE_PARTITION_EVAP_TABLES,
                              "water_balance_agreement_regressions.csv"))
print(statistics[dataset == "Ensemble median", .(agreement_metric, n_basins,
  slope_pp_per_unit, lower_95_pp_per_unit, upper_95_pp_per_unit, r_squared, p_value)])
