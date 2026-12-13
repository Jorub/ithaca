# Deeper descriptive environmental trees for basin filtering outcomes ---------
library(data.table)
library(rpart)
library(ggplot2)
source("source/partition_evap_analysis.R")

# Configuration ---------------------------------------------------------------
input_folder <- file.path(PATH_SAVE_PARTITION_EVAP, "basin_environments")
previous_folder <- file.path(input_folder, "regression_trees")
output_folder <- file.path(previous_folder, "deeper")
maximum_depth <- 5L
minimum_leaf_basins <- 3L
comparison_depths <- 1:5
validation_folds <- 5L
validation_repeats <- 10L
stability_runs <- 100L
stability_fraction <- .80
random_seed <- 20261130L

# Outcomes, predictor definitions, and observations are unchanged ---------------
previous <- readRDS(file.path(previous_folder, "environmental_regression_tree_results.rds"))
model_data <- copy(as.data.table(previous$model_data))
predictor_definitions <- copy(as.data.table(previous$predictors))
outcome_definitions <- copy(as.data.table(previous$outcomes))
predictors <- predictor_definitions$predictor
stopifnot(nrow(model_data) == 56L, !anyDuplicated(model_data$ma_basin),
  all(is.finite(as.matrix(model_data[, ..predictors]))))
dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
fwrite(model_data, file.path(output_folder, "basin_environmental_model_data.csv"))
fwrite(predictor_definitions, file.path(output_folder, "predictor_definitions.csv"))
fwrite(outcome_definitions, file.path(output_folder, "outcome_definitions.csv"))
models <- list()
all_memberships <- list()
all_leaves <- list()
all_rules <- list()
all_validation <- list()
all_performance <- list()
all_stability <- list()
all_usage <- list()

# Equal-weight basins; unpruned descriptive trees, not automatic group counts ---
for (target_index in seq_len(nrow(outcome_definitions))) {
  target <- outcome_definitions[target_index]
  outcome <- target$outcome
  assessable <- is.finite(model_data[[outcome]])
  if (outcome != "N_retained") assessable <- assessable & model_data$N_assessable_pairs > 0
  training <- as.data.frame(model_data[assessable, c(outcome, predictors), with = FALSE])
  rownames(training) <- model_data$ma_basin[assessable]
  formula <- reformulate(predictors, response = outcome)
  fit <- rpart(formula, data = training, method = "anova", x = TRUE, y = TRUE,
    control = rpart.control(maxdepth = maximum_depth, minsplit = 2 * minimum_leaf_basins,
      minbucket = minimum_leaf_basins, cp = 0, xval = 0,
      maxcompete = 0, maxsurrogate = 0, usesurrogate = 0))
  models[[outcome]] <- list(fit = fit, training = training)

  # Compare fixed depths on identical held-out folds; no full-data tuning/pruning.
  # Report every depth. Do not select the best CV depth and call that an unbiased score.
  validation <- list()
  for (repeat_index in seq_len(validation_repeats)) {
    set.seed(random_seed + 1000L * target_index + repeat_index)
    fold_id <- sample(rep(seq_len(validation_folds), length.out = nrow(training)))
    for (fold in seq_len(validation_folds)) {
      train_rows <- fold_id != fold
      test_rows <- !train_rows
      for (depth_limit in comparison_depths) {
        fold_fit <- rpart(formula, data = training[train_rows, , drop = FALSE], method = "anova",
          control = rpart.control(maxdepth = depth_limit, minsplit = 2 * minimum_leaf_basins,
            minbucket = minimum_leaf_basins, cp = 0, xval = 0,
            maxcompete = 0, maxsurrogate = 0, usesurrogate = 0))
        validation[[paste(repeat_index, fold, depth_limit, sep = "_")]] <- data.table(
          outcome = outcome, depth = depth_limit, repetition = repeat_index, fold = fold,
          ma_basin = rownames(training)[test_rows], observed = training[[outcome]][test_rows],
          predicted = as.numeric(predict(fold_fit, training[test_rows, , drop = FALSE])),
          baseline = mean(training[[outcome]][train_rows]))
      }
    }
  }
  validation <- rbindlist(validation)
  coverage <- validation[, .N, .(depth, repetition, ma_basin)]
  stopifnot(all(coverage$N == 1L), nrow(coverage) == length(comparison_depths) *
    validation_repeats * nrow(training))
  all_validation[[outcome]] <- validation
  performance <- validation[, .(N_basins = uniqueN(ma_basin),
    validation_RMSE = sqrt(mean((observed - predicted)^2)),
    baseline_RMSE = sqrt(mean((observed - baseline)^2)),
    validation_MAE = mean(abs(observed - predicted)),
    validation_improvement = 1 - mean((observed - predicted)^2) / mean((observed - baseline)^2)), depth]
  for (depth_limit in comparison_depths) {
    depth_fit <- rpart(formula, data = training, method = "anova",
      control = rpart.control(maxdepth = depth_limit, minsplit = 2 * minimum_leaf_basins,
        minbucket = minimum_leaf_basins, cp = 0, xval = 0,
        maxcompete = 0, maxsurrogate = 0, usesurrogate = 0))
    performance[depth == depth_limit, `:=`(
      leaves = sum(depth_fit$frame$var == "<leaf>"),
      training_R2 = 1 - mean((training[[outcome]] - predict(depth_fit, training))^2) /
        mean((training[[outcome]] - mean(training[[outcome]]))^2))]
  }
  performance[, outcome := outcome]
  all_performance[[outcome]] <- performance

  # Terminal-group membership and full environmental rules ---------------------
  nodes <- as.data.table(fit$frame, keep.rownames = "node")
  nodes[, node := as.integer(node)]
  nodes[, `:=`(depth = floor(log2(node)), terminal = var == "<leaf>")]
  membership <- copy(model_data[assessable])
  membership[, `:=`(outcome = outcome, leaf_node = nodes$node[fit$where],
    observed = get(outcome), fitted = as.numeric(predict(fit, training)))]
  leaves <- membership[, .(N_basins = .N, mean_outcome = mean(observed),
    minimum_outcome = min(observed), maximum_outcome = max(observed),
    retained_minimum = min(N_retained), retained_maximum = max(N_retained),
    basin_names = paste(basin_name, collapse = "; ")), .(outcome, leaf_node)]
  paths <- path.rpart(fit, nodes = leaves$leaf_node, pretty = 0, print.it = FALSE)
  leaves[, environmental_rule := vapply(paths, paste, collapse = " & ", FUN.VALUE = character(1))]
  stopifnot(all(leaves$N_basins >= minimum_leaf_basins), sum(leaves$N_basins) == nrow(training))
  all_memberships[[outcome]] <- membership
  all_leaves[[outcome]] <- leaves

  # Extract exact splits, including the left-child direction -------------------
  rules <- list()
  split_position <- 1L
  for (node_index in which(!nodes$terminal)) {
    split <- fit$splits[split_position, ]
    variable <- nodes$var[node_index]
    rules[[as.character(nodes$node[node_index])]] <- data.table(
      outcome = outcome, node = nodes$node[node_index], predictor = variable,
      description = predictor_definitions$description[match(variable, predictors)],
      threshold_percent = split["index"], left_relation = if (split["ncat"] < 0) "<" else ">=")
    split_position <- split_position + 1L + nodes$ncompete[node_index] + nodes$nsurrogate[node_index]
  }
  rules <- rbindlist(rules)
  all_rules[[outcome]] <- rules
  fwrite(rules, file.path(output_folder, paste0(target$file_key, "_split_rules.csv")))
  # Independently route every training basin to verify node IDs and directions.
  routed <- rep(1L, nrow(training))
  for (level in seq_len(maximum_depth)) {
    for (j in seq_len(nrow(rules))) {
      rule <- rules[j]
      rows <- which(routed == rule$node)
      if (!length(rows)) next
      left <- training[[rule$predictor]][rows] < rule$threshold_percent
      if (rule$left_relation == ">=") left <- !left
      routed[rows] <- 2L * rule$node + as.integer(!left)
    }
  }
  stopifnot(identical(as.integer(routed), as.integer(membership$leaf_node)),
    max(abs(membership$fitted - nodes$yval[match(routed, nodes$node)])) < 1e-10)

  # Stability: repeat the same full-tree procedure on 80% basin subsamples ------
  # Frequencies describe model sensitivity; they are not significance tests.
  stability <- list()
  usage <- list()
  for (run in seq_len(stability_runs)) {
    set.seed(random_seed + 100000L * target_index + run)
    rows <- sample(seq_len(nrow(training)), floor(stability_fraction * nrow(training)))
    sample_fit <- rpart(formula, data = training[rows, , drop = FALSE], method = "anova",
      control = rpart.control(maxdepth = maximum_depth, minsplit = 2 * minimum_leaf_basins,
        minbucket = minimum_leaf_basins, cp = 0, xval = 0,
        maxcompete = 0, maxsurrogate = 0, usesurrogate = 0))
    used <- unique(sample_fit$frame$var[sample_fit$frame$var != "<leaf>"])
    root <- sample_fit$frame$var[1]
    stability[[run]] <- data.table(outcome = outcome, run = run, root_variable = root,
      root_threshold_percent = if (root == "<leaf>") NA_real_ else sample_fit$splits[1, "index"],
      leaves = sum(sample_fit$frame$var == "<leaf>"))
    usage[[run]] <- data.table(outcome = outcome, run = run, predictor = predictors,
      used = predictors %chin% used)
  }
  all_stability[[outcome]] <- rbindlist(stability)
  all_usage[[outcome]] <- rbindlist(usage)

  # Readable tree: terminal nodes occupy equal horizontal space ---------------
  # Rank leaves by their root-to-leaf L/R path to preserve every fitted branch.
  leaf_nodes <- nodes[terminal == TRUE, node]
  path_keys <- vapply(leaf_nodes, function(node) {
    key <- ""
    while (node > 1L) {
      key <- paste0(node %% 2L, key)
      node <- node %/% 2L
    }
    key
  }, character(1))
  leaf_nodes <- leaf_nodes[order(path_keys)]
  nodes[, x := NA_real_]
  nodes[terminal == TRUE, x := match(node, leaf_nodes)]
  for (level in rev(0:maximum_depth)) {
    for (node_id in nodes[!terminal & depth == level, node]) {
      nodes[node == node_id, x := mean(nodes[node %in% c(2L * node_id, 2L * node_id + 1L), x])]
    }
  }
  nodes[, y := -depth]
  nodes[, label := paste0("Mean ", sprintf("%.1f", yval), target$unit, "
n = ", n)]
  for (j in seq_len(nrow(rules))) {
    rule <- rules[j]
    nodes[node == rule$node, label := paste0(
      paste(strwrap(rule$description, width = 24), collapse = "
"), "
",
      rule$left_relation, " ", format(signif(rule$threshold_percent, 4), trim = TRUE,
        scientific = FALSE), "%?
n = ", n)]
  }
  nodes[terminal == TRUE, label := paste0(label, "
Leaf ", node)]
  edges <- nodes[node != 1L, .(node, parent = node %/% 2L, xend = x, yend = y)]
  edges <- merge(edges, nodes[, .(parent = node, x, y)], by = "parent", all.x = TRUE)
  edges[, direction := fifelse(node %% 2L == 0L, "Yes", "No")]
  tree_plot <- ggplot() +
    geom_segment(data = edges, aes(x, y, xend = xend, yend = yend),
      linewidth = .65, colour = "gray45") +
    geom_label(data = edges, aes((x + xend) / 2, (y + yend) / 2, label = direction),
      fill = "white", label.size = 0, size = 3.5) +
    geom_label(data = nodes, aes(x, y, label = label, fill = terminal),
      size = 3.8, lineheight = 1.1, label.size = .35, label.padding = grid::unit(.3, "lines")) +
    scale_fill_manual(values = c("FALSE" = "#F2F2F2", "TRUE" = "#DCEAF5"), guide = "none") +
    scale_x_continuous(limits = c(.3, length(leaf_nodes) + .7)) +
    scale_y_continuous(limits = c(-max(nodes$depth) - .45, .5)) +
    labs(title = target$label,
      subtitle = paste0("Descriptive tree: maximum depth ", maximum_depth, "; minimum ",
        minimum_leaf_basins, " basins per leaf; ", nrow(training), " basins")) +
    theme_void(base_size = 15) + theme(plot.title = element_text(size = 23, face = "bold"),
      plot.subtitle = element_text(size = 15), plot.margin = margin(15, 15, 15, 15))
  for (format in c("png", "pdf")) {
    ggsave(file.path(output_folder, paste0("tree_", target$file_key, ".", format)), tree_plot,
      width = max(42, 6 * length(leaf_nodes)), height = 12 + 5 * max(nodes$depth),
      units = "cm", dpi = 180, bg = "white",
      device = if (format == "png") ragg::agg_png else grDevices::cairo_pdf)
  }
  message(target$label, ": ", length(leaf_nodes), " leaves; training R2 = ",
    round(performance[depth == maximum_depth, training_R2], 3),
    "; held-out RMSE = ", round(performance[depth == maximum_depth, validation_RMSE], 2))
}

# Auditable outputs and complexity comparison ---------------------------------
performance <- rbindlist(all_performance)
memberships <- rbindlist(all_memberships)
leaves <- rbindlist(all_leaves)
rules <- rbindlist(all_rules)
validation <- rbindlist(all_validation)
stability <- rbindlist(all_stability)
usage <- rbindlist(all_usage)
usage_summary <- usage[, .(frequency_percent = 100 * mean(used)), .(outcome, predictor)]
root_summary <- stability[, .(frequency_percent = 100 * .N / stability_runs,
  median_threshold_percent = median(root_threshold_percent, na.rm = TRUE)), .(outcome, root_variable)]
fwrite(performance, file.path(output_folder, "tree_depth_performance.csv"))
fwrite(memberships, file.path(output_folder, "tree_basin_memberships.csv"))
fwrite(leaves, file.path(output_folder, "tree_leaf_summaries.csv"))
fwrite(rules, file.path(output_folder, "tree_split_rules.csv"))
fwrite(validation, file.path(output_folder, "tree_cross_validated_predictions.csv"))
fwrite(stability, file.path(output_folder, "tree_subsample_runs.csv"))
fwrite(root_summary, file.path(output_folder, "tree_root_stability.csv"))
fwrite(usage_summary, file.path(output_folder, "tree_predictor_usage.csv"))
saveRDS(list(models = models, performance = performance, memberships = memberships,
  leaves = leaves, rules = rules, validation = validation, stability = stability,
  model_data = model_data, predictors = predictor_definitions, outcomes = outcome_definitions,
  settings = list(maxdepth = maximum_depth, minbucket = minimum_leaf_basins,
    pruning = "none; full descriptive tree", comparison_depths = comparison_depths,
    validation_repeats = validation_repeats, validation_folds = validation_folds,
    stability_runs = stability_runs, seed = random_seed)),
  file.path(output_folder, "environmental_deeper_tree_results.rds"))
performance <- merge(performance, outcome_definitions[, .(outcome, label)], by = "outcome")
performance[, label := factor(label, levels = outcome_definitions$label)]
complexity_plot <- ggplot(performance, aes(depth, validation_RMSE)) +
  geom_line(colour = "#1764AB", linewidth = .8) + geom_point(colour = "#1764AB", size = 2) +
  geom_line(aes(y = baseline_RMSE), colour = "gray55", linetype = "dashed") +
  facet_wrap(vars(label), scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = comparison_depths) +
  labs(x = "Maximum tree depth", y = "Held-out basin RMSE (outcome units)",
    caption = "Dashed: training-fold mean baseline. Same folds across depths; minimum 3 basins per leaf.") +
  theme_bw(base_size = 14) + theme(panel.grid.minor = element_blank(),
    strip.text = element_text(size = 12), plot.caption = element_text(hjust = 0))
for (format in c("png", "pdf")) {
  ggsave(file.path(output_folder, paste0("tree_depth_validation.", format)), complexity_plot,
    width = 30, height = 26, units = "cm", dpi = 180, bg = "white",
    device = if (format == "png") ragg::agg_png else grDevices::cairo_pdf)
}
