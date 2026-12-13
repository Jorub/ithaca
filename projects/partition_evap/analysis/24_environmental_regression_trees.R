# Readable environmental regression trees for basin filtering outcomes --------
library(data.table)
library(rpart)
library(ggplot2)
source("source/partition_evap_analysis.R")

# Configuration ---------------------------------------------------------------
input_folder <- file.path(PATH_SAVE_PARTITION_EVAP, "basin_environments")
output_folder <- file.path(input_folder, "regression_trees")
summary_file <- file.path(input_folder, "basin_environmental_summary.csv")
environment_file <- file.path(input_folder, "basin_environmental_area_fractions.csv")
climate_file <- file.path(input_folder, "basin_beck_v2_class_fractions.csv")
pair_summary_file <- file.path(input_folder, "basin_pair_metric_summaries.csv")
maximum_depth <- 3L
minimum_leaf_basins <- 6L
pruning_folds <- 10L
validation_folds <- 5L
validation_repeats <- 10L
stability_runs <- 100L
stability_fraction <- .80
random_seed <- 20261130L
figure_width_cm <- 42
figure_height_cm <- 24

# Preserve the 15 predictor definitions from the preliminary exploration.
# These descriptive models do not assign the manually reviewed basin groups.
predictor_definitions <- data.table(
  predictor = c("above800", "above1500", "boreal", "temperate_forest", "tropical_forest",
    "tropical_grassland", "cropland", "forest_cover", "shrubland", "savanna",
    "arid_climate", "cold_summer_climate", "tropical_climate", "low_et", "high_et"),
  category = c(rep("Elevation", 2), rep("Biome", 4), rep("Land cover", 4),
    rep("Climate", 3), rep("ET quantile", 2)),
  description = c("Area above 800 m", "Area above 1500 m", "Boreal-forest biome area",
    "Temperate-forest biome area", "Tropical/subtropical-forest biome area",
    "Tropical/subtropical-grassland biome area", "Cropland cover", "Forest cover",
    "Shrubland cover", "Savanna cover", "Arid-climate area",
    "Cold-summer/very-cold-winter D-climate area", "Tropical-climate area",
    "Area in lower two ET quintiles", "Area in upper two ET quintiles"),
  classes = list(c("800-1500", "1500-3000", "3000+"), c("1500-3000", "3000+"),
    "B. Forests", "T. Forests", "T/S Forests", "T/S Grasslands", "Croplands", "Forests",
    "Shrublands", "Savannas", c("BWh", "BWk", "BSh", "BSk"),
    c("Dfc", "Dsc", "Dwc", "Dfd", "Dsd", "Dwd"), c("Af", "Am", "Aw"),
    c("0-0.2", "0.2-0.4"), c("0.6-0.8", "0.8-1"))
)
outcome_definitions <- data.table(
  outcome = c("consistency_percent", "N_retained", "median_compensation_percent",
    "median_gap_pp", "median_large_difference_area_percent"),
  file_key = c("consistency", "retained_products", "compensation", "basin_grid_gap", "large_difference_area"),
  label = c("Basin-grid consistency", "Number of retained products", "Median spatial compensation",
    "Median absolute basin-grid gap", "Median area with grid-cell difference >20%"),
  unit = c("%", " products", "%", " pp", "%")
)

# Existing accepted outcomes and environmental fractions ----------------------
stopifnot(all(file.exists(c(summary_file, environment_file, climate_file, pair_summary_file))))
basins <- fread(summary_file, colClasses = c(ma_basin = "character"))[
  , .(ma_basin, basin_name, N_retained, N_assessable_pairs, N_joint_pass, proportion_joint)]
basins <- basins[order(as.integer(ma_basin))]
basins[, consistency_percent := 100 * proportion_joint]
pair_metrics <- fread(pair_summary_file, colClasses = c(ma_basin = "character"))[
  population == "Retained products" & metric %in% c("compensation", "gap_pp", "large_difference_fraction"),
  .(ma_basin, metric, median)]
pair_wide <- dcast(pair_metrics, ma_basin ~ metric, value.var = "median")
setnames(pair_wide, c("compensation", "gap_pp", "large_difference_fraction"),
  c("median_compensation_percent", "median_gap_pp", "median_large_difference_area_percent"))
# Saved profile summaries already express compensation and area in percent.
model_data <- merge(basins, pair_wide, by = "ma_basin", all.x = TRUE, sort = FALSE)
environment <- fread(environment_file, colClasses = c(ma_basin = "character"))[
  , .(ma_basin, category = environmental_category, class = environmental_class, area_fraction)]
climate <- fread(climate_file, colClasses = c(ma_basin = "character"))[
  , .(ma_basin, category = "Climate", class = KG_beck_v2, area_fraction)]
fractions <- rbindlist(list(environment, climate))
for (i in seq_len(nrow(predictor_definitions))) {
  descriptor <- predictor_definitions[i]
  values <- fractions[category == descriptor$category & class %chin% descriptor$classes[[1]],
    .(value_percent = 100 * sum(area_fraction)), ma_basin]
  model_data[values, on = "ma_basin", (descriptor$predictor) := i.value_percent]
}
predictors <- predictor_definitions$predictor
stopifnot(!anyDuplicated(model_data$ma_basin), nrow(model_data) == 56L,
  all(is.finite(as.matrix(model_data[, ..predictors]))),
  all(model_data[N_assessable_pairs == 0, is.na(consistency_percent)]),
  all(model_data[N_assessable_pairs > 0, is.finite(consistency_percent)]))

# Same model procedure for each outcome: equal basin weights and a shallow tree.
# Pairwise medians remain unavailable without a pair; retained count includes 0/1.
dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
fwrite(model_data, file.path(output_folder, "basin_environmental_model_data.csv"))
fwrite(predictor_definitions, file.path(output_folder, "predictor_definitions.csv"))
fwrite(outcome_definitions, file.path(output_folder, "outcome_definitions.csv"))
model_results <- list()
performance <- list()
all_memberships <- list()
all_leaves <- list()
all_stability <- list()
all_validation <- list()
for (target_index in seq_len(nrow(outcome_definitions))) {
  target <- outcome_definitions[target_index]
  outcome <- target$outcome
  assessable <- is.finite(model_data[[outcome]])
  if (outcome != "N_retained") assessable <- assessable & model_data$N_assessable_pairs > 0
  basin_ids <- model_data$ma_basin[assessable]
  training <- as.data.frame(model_data[assessable, c(outcome, predictors), with = FALSE])
  rownames(training) <- basin_ids
  formula <- reformulate(predictors, response = outcome)
  set.seed(random_seed + target_index)
  shallow <- rpart(formula, data = training, method = "anova", x = TRUE, y = TRUE,
    control = rpart.control(maxdepth = maximum_depth, minsplit = 2 * minimum_leaf_basins,
      minbucket = minimum_leaf_basins, cp = 0, xval = pruning_folds,
      maxcompete = 3, maxsurrogate = 0, usesurrogate = 0))
  cp_table <- as.data.table(shallow$cptable)
  if (nrow(cp_table) > 1 && all(c("xerror", "xstd") %in% names(cp_table))) {
    best_row <- which.min(cp_table$xerror)
    one_se_limit <- cp_table$xerror[best_row] + cp_table$xstd[best_row]
    selected_cp <- cp_table[xerror <= one_se_limit, CP][1]
  } else selected_cp <- cp_table$CP[1]
  fit <- prune(shallow, cp = selected_cp)
  fwrite(cp_table, file.path(output_folder, paste0(target$file_key, "_pruning.csv")))

  # Repeated outer validation: pruning is selected inside each training fold.
  validation <- list()
  for (repeat_index in seq_len(validation_repeats)) {
    set.seed(random_seed + 1000L * target_index + repeat_index)
    fold_id <- sample(rep(seq_len(validation_folds), length.out = nrow(training)))
    for (fold in seq_len(validation_folds)) {
      train_rows <- fold_id != fold
      test_rows <- !train_rows
      fold_tree <- rpart(formula, data = training[train_rows, , drop = FALSE], method = "anova",
        control = rpart.control(maxdepth = maximum_depth, minsplit = 2 * minimum_leaf_basins,
          minbucket = minimum_leaf_basins, cp = 0, xval = validation_folds,
          maxcompete = 0, maxsurrogate = 0, usesurrogate = 0))
      fold_cp <- fold_tree$cptable
      if (nrow(fold_cp) > 1 && all(c("xerror", "xstd") %in% colnames(fold_cp))) {
        best <- which.min(fold_cp[, "xerror"])
        limit <- fold_cp[best, "xerror"] + fold_cp[best, "xstd"]
        fold_pruned <- prune(fold_tree, cp = fold_cp[which(fold_cp[, "xerror"] <= limit)[1], "CP"])
      } else fold_pruned <- fold_tree
      validation[[paste(repeat_index, fold, sep = "_")]] <- data.table(
        outcome = outcome, repetition = repeat_index, fold = fold,
        ma_basin = rownames(training)[test_rows], observed = training[[outcome]][test_rows],
        predicted = as.numeric(predict(fold_pruned, training[test_rows, , drop = FALSE])),
        baseline = mean(training[[outcome]][train_rows]))
    }
  }
  validation <- rbindlist(validation)
  all_validation[[outcome]] <- validation

  # Root-split stability under subsampling, without duplicating basins.
  stability <- list()
  for (stability_index in seq_len(stability_runs)) {
    set.seed(random_seed + 100000L * target_index + stability_index)
    sample_rows <- sample(seq_len(nrow(training)), floor(stability_fraction * nrow(training)))
    sample_tree <- rpart(formula, data = training[sample_rows, , drop = FALSE], method = "anova",
      control = rpart.control(maxdepth = maximum_depth, minsplit = 2 * minimum_leaf_basins,
        minbucket = minimum_leaf_basins, cp = 0, xval = validation_folds,
        maxcompete = 0, maxsurrogate = 0, usesurrogate = 0))
    sample_cp <- sample_tree$cptable
    if (nrow(sample_cp) > 1 && all(c("xerror", "xstd") %in% colnames(sample_cp))) {
      best <- which.min(sample_cp[, "xerror"])
      limit <- sample_cp[best, "xerror"] + sample_cp[best, "xstd"]
      sample_tree <- prune(sample_tree, cp = sample_cp[which(sample_cp[, "xerror"] <= limit)[1], "CP"])
    }
    root_variable <- sample_tree$frame$var[1]
    stability[[stability_index]] <- data.table(outcome = outcome, run = stability_index,
      root_variable = root_variable,
      root_threshold_percent = if (root_variable == "<leaf>") NA_real_ else sample_tree$splits[1, "index"],
      leaves = sum(sample_tree$frame$var == "<leaf>"),
      used_predictors = paste(unique(sample_tree$frame$var[sample_tree$frame$var != "<leaf>"]),
        collapse = ";"))
  }
  stability <- rbindlist(stability)
  all_stability[[outcome]] <- stability

  # Membership and original-scale observed means of the selected terminal nodes.
  frame <- fit$frame
  node_ids <- as.integer(rownames(frame))
  leaf_for_basin <- node_ids[fit$where]
  membership <- copy(model_data[assessable])
  membership[, `:=`(outcome = outcome,
    leaf_node = leaf_for_basin[match(ma_basin, rownames(training))],
    observed = get(outcome), fitted = as.numeric(predict(fit, training))[match(ma_basin, rownames(training))])]
  leaves <- membership[, .(N_basins = .N, mean_outcome = mean(observed),
    minimum_outcome = min(observed), maximum_outcome = max(observed),
    retained_minimum = min(N_retained), retained_maximum = max(N_retained),
    basin_names = paste(basin_name, collapse = "; ")), .(outcome, leaf_node)]
  paths <- path.rpart(fit, nodes = leaves$leaf_node, pretty = 0, print.it = FALSE)
  leaves[, environmental_rule := vapply(paths, paste, collapse = " & ", FUN.VALUE = character(1))]
  all_memberships[[outcome]] <- membership
  all_leaves[[outcome]] <- leaves
  training_mse <- mean((training[[outcome]] - as.numeric(predict(fit, training)))^2)
  validation_mse <- mean((validation$observed - validation$predicted)^2)
  baseline_mse <- mean((validation$observed - validation$baseline)^2)
  performance[[outcome]] <- data.table(outcome = outcome, N_basins = nrow(training),
    excluded_basins = paste(model_data$basin_name[!assessable], collapse = "; "),
    selected_leaves = sum(fit$frame$var == "<leaf>"),
    shallow_leaves = sum(shallow$frame$var == "<leaf>"),
    selected_root = fit$frame$var[1], selected_cp = selected_cp,
    training_R2 = 1 - training_mse / mean((training[[outcome]] - mean(training[[outcome]]))^2),
    validation_RMSE = sqrt(validation_mse), baseline_RMSE = sqrt(baseline_mse),
    validation_MAE = mean(abs(validation$observed - validation$predicted)),
    validation_improvement = 1 - validation_mse / baseline_mse)
  model_results[[outcome]] <- list(selected = fit, shallow = shallow,
    training = training, basin_ids = basin_ids, cp_table = cp_table)

  # Tree drawing: heap positions retain the fitted split directions exactly.
  for (version in c("selected", "shallow")) {
    drawing_fit <- if (version == "selected") fit else shallow
    drawing_frame <- drawing_fit$frame
    nodes <- as.data.table(drawing_frame, keep.rownames = "node")
    nodes[, node := as.integer(node)]
    nodes[, `:=`(depth = floor(log2(node)), terminal = var == "<leaf>")]
    nodes[, `:=`(x = (node - 2^depth + .5) / 2^depth, y = -depth)]
    nodes[, label := paste0("Mean: ", sprintf("%.1f", yval), target$unit,
      "\nn = ", n, " basins")]
    split_position <- 1L
    split_conditions <- list()
    for (node_index in which(!nodes$terminal)) {
      split <- drawing_fit$splits[split_position, ]
      predictor <- nodes$var[node_index]
      threshold <- split["index"]
      relation <- if (split["ncat"] < 0) "<" else ">="
      description <- predictor_definitions[predictor == nodes$var[node_index], description]
      if (length(description) != 1L) description <- predictor_definitions$description[match(predictor, predictors)]
      nodes$label[node_index] <- paste0(paste(strwrap(description, width = 29), collapse = "\n"),
        "\n", relation, " ", format(signif(threshold, 4), trim = TRUE, scientific = FALSE),
        "%?\nn = ", nodes$n[node_index], " basins")
      split_conditions[[as.character(nodes$node[node_index])]] <- data.table(
        outcome = outcome, version = version, node = nodes$node[node_index], predictor = predictor,
        threshold_percent = threshold, left_relation = relation)
      split_position <- split_position + 1L + nodes$ncompete[node_index] + nodes$nsurrogate[node_index]
    }
    edges <- nodes[node != 1L, .(node, parent = node %/% 2L, xend = x, yend = y)]
    edges <- merge(edges, nodes[, .(parent = node, x, y)], by = "parent", all.x = TRUE)
    edges[, direction := fifelse(node %% 2L == 0L, "Yes", "No")]
    tree_plot <- ggplot() +
      geom_segment(data = edges, aes(x, y, xend = xend, yend = yend), linewidth = .65, colour = "gray45") +
      geom_label(data = edges, aes((x + xend) / 2, (y + yend) / 2, label = direction),
        fill = "white", label.size = 0, size = 4) +
      geom_label(data = nodes, aes(x, y, label = label, fill = terminal),
        size = 4.2, lineheight = 1.1, label.size = .4, label.padding = grid::unit(.3, "lines")) +
      scale_fill_manual(values = c("FALSE" = "#F2F2F2", "TRUE" = "#DCEAF5"), guide = "none") +
      scale_x_continuous(limits = c(-.02, 1.02)) +
      scale_y_continuous(limits = c(-max(1, max(nodes$depth)) - .5, .5)) +
      labs(title = target$label,
        subtitle = paste0(if (version == "selected") "Cross-validation-pruned tree" else "Unpruned shallow tree",
          "; ", nrow(training), " basins; environmental area fractions in percent")) +
      theme_void(base_size = 15) + theme(plot.title = element_text(size = 22, face = "bold"),
        plot.subtitle = element_text(size = 14), plot.margin = margin(15, 15, 15, 15))
    suffix <- if (version == "selected") "" else "_shallow"
    for (format in c("png", "pdf")) {
      ggsave(file.path(output_folder, paste0("tree_", target$file_key, suffix, ".", format)),
        tree_plot, width = if (sum(nodes$terminal) <= 4) 30 else figure_width_cm,
        height = if (max(nodes$depth) <= 2) 18 else figure_height_cm, units = "cm", dpi = 200,
        bg = "white", device = if (format == "png") ragg::agg_png else grDevices::cairo_pdf)
    }
    if (length(split_conditions)) fwrite(rbindlist(split_conditions),
      file.path(output_folder, paste0(target$file_key, suffix, "_split_rules.csv")))
  }
  message(target$label, ": n = ", nrow(training), "; leaves = ", nrow(leaves),
    "; root = ", fit$frame$var[1], "; CV improvement = ",
    round(100 * (1 - validation_mse / baseline_mse), 1), "%")
}

# Complete numerical outputs and model objects --------------------------------
performance <- rbindlist(performance)
all_memberships <- rbindlist(all_memberships, fill = TRUE)
all_leaves <- rbindlist(all_leaves)
all_stability <- rbindlist(all_stability)
all_validation <- rbindlist(all_validation)
stability_summary <- all_stability[, .(N_runs = .N,
  median_threshold_percent = median(root_threshold_percent, na.rm = TRUE)), .(outcome, root_variable)]
stability_summary[, frequency_percent := 100 * N_runs / stability_runs]
setorder(stability_summary, outcome, -frequency_percent)
fwrite(performance, file.path(output_folder, "tree_performance.csv"))
fwrite(all_memberships, file.path(output_folder, "tree_basin_memberships.csv"))
fwrite(all_leaves, file.path(output_folder, "tree_leaf_summaries.csv"))
fwrite(all_stability, file.path(output_folder, "tree_subsample_runs.csv"))
fwrite(stability_summary, file.path(output_folder, "tree_root_stability.csv"))
fwrite(all_validation, file.path(output_folder, "tree_cross_validated_predictions.csv"))
saveRDS(list(models = model_results, performance = performance, memberships = all_memberships,
  leaves = all_leaves, stability = all_stability, validation = all_validation,
  model_data = model_data, predictors = predictor_definitions, outcomes = outcome_definitions,
  settings = list(maxdepth = maximum_depth, minbucket = minimum_leaf_basins,
    pruning_rule = "smallest tree within one standard error of minimum CV error",
    validation_repeats = validation_repeats, validation_folds = validation_folds,
    stability_runs = stability_runs, stability_fraction = stability_fraction,
    seed = random_seed, weighting = "one equal-weight observation per basin")),
  file.path(output_folder, "environmental_regression_tree_results.rds"))

# Sensitivity of retained-count pruning to allowing smaller terminal groups.
count_sensitivity <- list()
for (minimum_size in c(3L, 4L, minimum_leaf_basins)) {
  set.seed(random_seed + 2L)
  count_tree <- rpart(N_retained ~ ., data = model_results$N_retained$training, method = "anova",
    control = rpart.control(maxdepth = maximum_depth, minsplit = 2 * minimum_size,
      minbucket = minimum_size, cp = 0, xval = pruning_folds,
      maxcompete = 0, maxsurrogate = 0, usesurrogate = 0))
  count_cp <- count_tree$cptable
  best <- which.min(count_cp[, "xerror"])
  limit <- count_cp[best, "xerror"] + count_cp[best, "xstd"]
  count_selected <- prune(count_tree, cp = count_cp[which(count_cp[, "xerror"] <= limit)[1], "CP"])
  count_sensitivity[[as.character(minimum_size)]] <- data.table(minimum_leaf_basins = minimum_size,
    selected_leaves = sum(count_selected$frame$var == "<leaf>"),
    selected_root = count_selected$frame$var[1], shallow_root = count_tree$frame$var[1])
}
fwrite(rbindlist(count_sensitivity), file.path(output_folder, "retained_count_minimum_leaf_sensitivity.csv"))
