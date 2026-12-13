# K-means elbow exploration using basin environmental composition -------------
library(data.table)
library(ggplot2)
source("source/partition_evap_analysis.R")

# Configuration ---------------------------------------------------------------
# Run from the repository root after basin environmental composition.
input_folder <- file.path(PATH_SAVE_PARTITION_EVAP, "basin_environments")
output_folder <- file.path(input_folder, "kmeans_clustering")
environment_file <- file.path(input_folder, "basin_environmental_area_fractions.csv")
climate_file <- file.path(input_folder, "basin_beck_v2_class_fractions.csv")
membership_file <- Sys.getenv("ITHACA_BASIN_GROUPS", unset = file.path(
  "projects", "partition_evap", "figures_manuscript", "basin_environment_groups.csv"))
environment_order <- c("Land cover", "Biome", "Climate (Beck v2)", "Elevation", "ET quantile")
k_values <- 1:15
n_random_starts <- 500L
maximum_iterations <- 200L
random_seed <- 20261130L
preprocessing_modes <- c("Square-root fractions", "Untransformed fractions")
figure_width_cm <- 25
figure_height_cm <- 15
figure_dpi <- 300

# Environmental fractions only: retain no outcome fields in the feature table.
stopifnot(all(file.exists(c(environment_file, climate_file, membership_file))))
environment <- fread(environment_file, colClasses = c(ma_basin = "character"))[
  , .(ma_basin, environmental_category, environmental_class, area_fraction)]
climate <- fread(climate_file, colClasses = c(ma_basin = "character"))[
  , .(ma_basin, environmental_category = "Climate (Beck v2)",
    environmental_class = KG_beck_v2, area_fraction)]
membership <- fread(membership_file, colClasses = c(ma_basin = "character"))
basins <- membership[, .(ma_basin, basin_name, discussion_group)]
basins <- basins[order(as.integer(ma_basin))]
fractions <- rbindlist(list(environment, climate), use.names = TRUE)
stopifnot(!anyDuplicated(basins$ma_basin),
  !anyDuplicated(fractions[, .(ma_basin, environmental_category, environmental_class)]),
  all(is.finite(fractions$area_fraction)), all(between(fractions$area_fraction, 0, 1)),
  setequal(fractions$ma_basin, basins$ma_basin),
  setequal(fractions$environmental_category, environment_order))
fraction_checks <- fractions[, .(fraction_sum = sum(area_fraction)),
  .(ma_basin, environmental_category)]
stopifnot(nrow(fraction_checks) == nrow(basins) * length(environment_order),
  all(abs(fraction_checks$fraction_sum - 1) < 1e-10))

# Keep all observed classes, including zero fractions in individual basins.
features <- fractions[, .(maximum_fraction = max(area_fraction)),
  .(environmental_category, environmental_class)][maximum_fraction > 0]
features[, category_order := match(environmental_category, environment_order)]
setorder(features, category_order, environmental_class)
features[, feature := paste(environmental_category, environmental_class, sep = "::")]
fractions <- merge(fractions, features[, .(environmental_category, environmental_class, feature)],
  by = c("environmental_category", "environmental_class"))
wide <- dcast(fractions, ma_basin ~ feature, value.var = "area_fraction", fill = 0)
wide <- wide[match(basins$ma_basin, wide$ma_basin)]
proportions <- as.matrix(wide[, features$feature, with = FALSE])
rownames(proportions) <- basins$ma_basin
stopifnot(!anyNA(proportions), max(k_values) < nrow(proportions), min(k_values) == 1)

# Equal category weighting; do not standardise rare class columns to unit variance.
# The squared Euclidean distance between square-root rows equals the mean of
# the five category-specific squared Hellinger distances. Ordered bands are
# treated as composition classes in this initial k-means baseline.
diagnostics <- list()
assignments <- list()
centres <- list()
class_means <- list()
models <- list()
for (mode_index in seq_along(preprocessing_modes)) {
  mode <- preprocessing_modes[mode_index]
  x <- if (mode == "Square-root fractions") sqrt(proportions) else proportions
  x <- x / sqrt(2 * length(environment_order))
  if (mode == "Square-root fractions") {
    for (category in environment_order) {
      columns <- which(features$environmental_category == category)
      stopifnot(all(abs(rowSums(x[, columns, drop = FALSE]^2) -
        1 / (2 * length(environment_order))) < 1e-10))
    }
  }
  mode_models <- list()
  for (k in k_values) {
    set.seed(random_seed + 1000L * mode_index + k)
    fit <- stats::kmeans(x, centers = k,
      nstart = if (k == 1) 1L else n_random_starts,
      iter.max = maximum_iterations, algorithm = "Hartigan-Wong")
    stopifnot(is.null(fit$ifault) || fit$ifault == 0L,
      length(unique(fit$cluster)) == k, all(fit$size > 0))
    run_key <- paste(mode_index, k, sep = "_")
    diagnostics[[run_key]] <- data.table(preprocessing = mode, k = k,
      total_within_ss = fit$tot.withinss, total_ss = fit$totss,
      remaining_variation_percent = 100 * fit$tot.withinss / fit$totss,
      explained_variation_percent = 100 * fit$betweenss / fit$totss,
      smallest_cluster = min(fit$size), largest_cluster = max(fit$size),
      iterations = fit$iter, random_starts = if (k == 1) 1L else n_random_starts)
    assignment <- copy(basins)
    assignment[, `:=`(preprocessing = mode, k = k,
      cluster = as.integer(fit$cluster[match(ma_basin, names(fit$cluster))]))]
    stopifnot(!anyNA(assignment$cluster))
    assignments[[run_key]] <- assignment
    centre <- as.data.table(fit$centers, keep.rownames = "cluster")
    centre[, `:=`(preprocessing = mode, k = k)]
    centres[[run_key]] <- centre
    # Mean original fractions describe cluster environments; they are not the
    # transformed-space k-means centres when square roots are used.
    cluster_fractions <- merge(fractions, assignment[, .(ma_basin, cluster)], by = "ma_basin")
    description <- cluster_fractions[, .(mean_area_fraction = mean(area_fraction)),
      .(cluster, environmental_category, environmental_class)]
    description[, `:=`(preprocessing = mode, k = k)]
    class_means[[run_key]] <- description
    mode_models[[as.character(k)]] <- fit
  }
  models[[mode]] <- mode_models
}
diagnostics <- rbindlist(diagnostics)
assignments <- rbindlist(assignments)
centres <- rbindlist(centres)
class_means <- rbindlist(class_means)
setorder(diagnostics, preprocessing, k)
diagnostics[, improvement_from_previous_k_pp :=
  data.table::shift(remaining_variation_percent) - remaining_variation_percent, preprocessing]
stopifnot(all(diagnostics$improvement_from_previous_k_pp >= -1e-8, na.rm = TRUE),
  nrow(assignments) == nrow(basins) * length(k_values) * length(preprocessing_modes))
diagnostics[, preprocessing := factor(preprocessing, levels = preprocessing_modes)]

# Elbow figures: no cluster number is selected automatically ------------------
plot_theme <- theme_bw(base_size = 15) + theme(
  panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
  plot.title = element_text(face = "bold", size = 17),
  plot.subtitle = element_text(size = 12), legend.position = "bottom")
primary <- diagnostics[preprocessing == "Square-root fractions"]
elbow <- ggplot(primary, aes(k, remaining_variation_percent)) +
  geom_line(colour = "#2166AC", linewidth = .9) +
  geom_point(colour = "#2166AC", size = 2.7) +
  scale_x_continuous(breaks = k_values) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = "Number of clusters (k)",
    y = "Within-cluster variation (% of k = 1)",
    title = "K-means elbow: environmental composition",
    subtitle = paste0(nrow(basins), " basins; five equally weighted categories; ",
      n_random_starts, " random starts per k")) + plot_theme
gain <- ggplot(primary[k > 1], aes(k, improvement_from_previous_k_pp)) +
  geom_col(fill = "#2166AC", width = .7) +
  scale_x_continuous(breaks = k_values[k_values > 1]) +
  labs(x = "Number of clusters (k)", y = "Additional reduction (percentage points)",
    title = "Gain from adding one cluster") + plot_theme
sensitivity <- ggplot(diagnostics,
  aes(k, remaining_variation_percent, colour = preprocessing, linetype = preprocessing)) +
  geom_line(linewidth = .9) + geom_point(size = 2.4) +
  scale_colour_manual(values = c("#2166AC", "#D95F02")) +
  scale_x_continuous(breaks = k_values) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = "Number of clusters (k)", y = "Within-cluster variation (% of k = 1)",
    colour = NULL, linetype = NULL, title = "Elbow sensitivity to fraction transformation",
    subtitle = "Each curve is relative to its own k = 1 variation") + plot_theme

# Save numerical evidence, every solution and readable method settings --------
dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
fwrite(diagnostics, file.path(output_folder, "kmeans_elbow_diagnostics.csv"))
fwrite(assignments, file.path(output_folder, "kmeans_basin_assignments_all_k.csv"))
fwrite(centres, file.path(output_folder, "kmeans_centres_transformed.csv"))
fwrite(class_means, file.path(output_folder, "kmeans_cluster_mean_area_fractions.csv"))
fwrite(features, file.path(output_folder, "kmeans_environmental_features.csv"))
fwrite(wide, file.path(output_folder, "kmeans_input_area_fractions.csv"))
saveRDS(list(models = models, diagnostics = diagnostics, assignments = assignments,
  mean_area_fractions = class_means, proportions = proportions, features = features,
  settings = list(k_values = k_values, nstart = n_random_starts,
    iter.max = maximum_iterations, seed = random_seed,
    category_weights = setNames(rep(1 / length(environment_order),
      length(environment_order)), environment_order), climate_resolution = "full Beck v2",
    outcomes_used = FALSE)), file.path(output_folder, "kmeans_environmental_results.rds"))
for (plot_name in c("elbow", "gain", "sensitivity")) {
  plot <- switch(plot_name, elbow = elbow, gain = gain, sensitivity = sensitivity)
  for (format in c("png", "pdf")) {
    ggsave(file.path(output_folder, paste0("kmeans_", plot_name, ".", format)), plot,
      width = figure_width_cm, height = figure_height_cm, units = "cm", dpi = figure_dpi,
      bg = "white", device = if (format == "png") ragg::agg_png else grDevices::cairo_pdf)
  }
}
writeLines(c("# K-means environmental clustering: elbow exploration", "",
  paste0("All ", nrow(basins), " basins are clustered for k = ", min(k_values),
    "–", max(k_values), ". No existing group, retention count or consistency value enters the clustering."), "",
  "Inputs are assessed-area fractions of land cover, biome, detailed Beck v2 climate, elevation and global ET quintiles. Globally absent classes are omitted. Each category sums to one in every basin; absent classes within basins remain zero.", "",
  "The primary representation is sqrt(fraction) / sqrt(2 × 5). Squared Euclidean distance is consequently the average squared Hellinger distance across the five categories, giving each category the same maximum contribution. Individual class columns are not standardised to unit variance. Elevation and ET bands are treated as composition classes in this initial baseline, without a separate ordinal-distance model.", "",
  "A sensitivity run uses untransformed fractions with the same category scaling. Its elbow is normalised to its own k = 1 variation; the two preprocessing objectives are not compared in absolute units.", "",
  paste0("K-means uses Hartigan–Wong, ", n_random_starts,
    " random initialisations per k > 1, a maximum of ", maximum_iterations,
    " iterations and recorded deterministic seeds. All fitted solutions are saved."), "",
  "kmeans_elbow.png/.pdf shows the primary curve; kmeans_gain.png/.pdf shows each additional reduction; kmeans_sensitivity.png/.pdf compares transformations. CSV files provide diagnostics, every basin assignment and original-scale mean class fractions for every cluster solution. Cluster numbers have no inherent order and may differ between k values.", "",
  "No k has been selected, no groups have been renamed, and the existing grouped figure and findings note have not been changed. Elbow shapes describe the chosen representation and are not evidence that environmentally discrete groups must exist."
), file.path(output_folder, "README.md"))
message("Saved ", length(models) * length(k_values), " k-means solutions and elbow figures.")
