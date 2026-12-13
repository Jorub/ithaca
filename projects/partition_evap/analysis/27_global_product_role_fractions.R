# Global area fractions and within-category ranks of the five binary roles ----
library(data.table)
source("source/partition_evap_analysis.R")

# Configuration ---------------------------------------------------------------
score_names <- c("score_mean_below_q25", "score_mean_above_q75", "score_mean_central",
  "score_match_below_average", "score_match_at_or_above_average")
output_file <- file.path(PATH_SAVE_PARTITION_EVAP, "global_product_role_area_fractions.rds")
output_table <- file.path(PATH_SAVE_PARTITION_EVAP_TABLES, "global_product_role_area_fractions.csv")

# Weight each binary score by assessed grid-cell area, separately per product.
scores <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "grid_product_role_scores.rds")))
role_definitions <- attr(scores, "definitions")
stopifnot(setequal(scores$dataset, ANALYSIS_DATASETS),
  !anyDuplicated(scores[, .(lon, lat, dataset)]),
  all(is.finite(scores$area) & scores$area > 0), !anyNA(scores$product_present),
  all(vapply(scores[, ..score_names], function(x) all(is.na(x) | x %in% 0:1), logical(1))))
cell_areas <- unique(scores[, .(lon, lat, area)])
stopifnot(!anyDuplicated(cell_areas[, .(lon, lat)]))
domain_area <- sum(cell_areas$area)
fractions <- rbindlist(lapply(score_names, function(role) {
  scores[, {
    values <- get(role)
    assessed <- product_present & !is.na(values)
    stopifnot(all(!is.na(values[product_present])), all(is.na(values[!product_present])))
    assessed_area <- sum(area[assessed])
    category_area <- sum(area[assessed] * values[assessed])
    .(score = role, N_assessed_cells = sum(assessed), assessed_area = assessed_area,
      category_area = category_area,
      area_fraction_pct = if (assessed_area > 0) 100 * category_area / assessed_area else NA_real_)
  }, dataset]
}))
fractions[, `:=`(domain_area = domain_area, assessed_domain_pct = 100 * assessed_area / domain_area)]
# Rank 1 is the largest fraction. Exact ties share the minimum rank (1, 1, 3).
fractions[, rank := frank(-area_fraction_pct, ties.method = "min", na.last = "keep"), score]
stopifnot(all(fractions[is.finite(area_fraction_pct), area_fraction_pct] >= 0),
  all(fractions[is.finite(area_fraction_pct), area_fraction_pct] <= 100))
partition_checks <- fractions[, .(mean_total = sum(area_fraction_pct[score %in% score_names[1:3]]),
  match_total = sum(area_fraction_pct[score %in% score_names[4:5]])), dataset]
stopifnot(all(is.na(partition_checks$mean_total) | abs(partition_checks$mean_total - 100) < 1e-10),
  all(is.na(partition_checks$match_total) | abs(partition_checks$match_total - 100) < 1e-10))
setorder(fractions, score, rank, dataset)
attr(fractions, "definitions") <- list(grid_roles = role_definitions,
  denominator = "each product's assessed area in the eligible global grid; missing products excluded",
  weighting = "input grid-cell area", fraction_units = "percent", rank = "descending within score; exact ties share minimum rank")
dir.create(PATH_SAVE_PARTITION_EVAP_TABLES, recursive = TRUE, showWarnings = FALSE)
saveRDS(fractions, output_file)
fwrite(fractions, output_table)
message("Saved global area fractions and within-category ranks: ", nrow(fractions), " product/category combinations.")
