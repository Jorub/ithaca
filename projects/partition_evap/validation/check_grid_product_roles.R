# Synthetic checks of the five product-level grid-cell roles ------------------
library(data.table)

# Configuration ---------------------------------------------------------------
repo <- Sys.getenv("ITHACA_REPO_ROOT", ".")
script <- file.path(repo, "projects/partition_evap/analysis/26_grid_product_roles.R")
scratch <- tempfile("grid_product_roles_")
dir.create(scratch)
env <- new.env(parent = globalenv())
env$source <- function(...) invisible(NULL)
env$ANALYSIS_DATASETS <- letters[1:5]
env$MIN_N_DATASETS <- 4L
env$MIN_VALID_PAIRS <- 6L
env$period_start <- as.Date("2000-01-01")
env$period_end <- as.Date("2019-12-31")
env$PATH_SAVE_PARTITION_EVAP <- scratch
env$PATH_SAVE_PARTITION_EVAP_TABLES <- file.path(scratch, "tables")

# Cell 1 is a star: product a matches all four peers; b-e match only a.
# Cell 2 has four present products and all pairs match; cell 3 has no matches.
means <- CJ(lon = 1:3, lat = 0, dataset = env$ANALYSIS_DATASETS)
means <- means[!(lon == 2 & dataset == "e")]
means[, `:=`(evap_mean = match(dataset, letters) - 1, area = 1)]
means[lon == 2, evap_mean := 10]
means[lon == 3, evap_mean := c(0, .003, .004, .005, 1)]
pair_parts <- list()
for (cell in 1:3) {
  products <- means[lon == cell, dataset]
  combinations <- t(combn(products, 2))
  x <- data.table(lon = cell, lat = 0, dataset.x = combinations[, 1],
    dataset.y = combinations[, 2], KS_test_p = .01)
  if (cell == 1) x[dataset.x == "a", KS_test_p := 1]
  if (cell == 1) x[dataset.x == "b" & dataset.y == "c", KS_test_p := .05]
  if (cell == 2) x[, KS_test_p := 1]
  pair_parts[[cell]] <- x
}
pairs <- rbindlist(pair_parts)
existing <- data.table(lon = 1:3, lat = 0, counts = c(10, 6, 10),
  matches = c(4, 6, 0), index = c(.4, 1, 0))
saveRDS(means, file.path(scratch, "evap_datasets_grid_mean.rds"))
saveRDS(pairs, file.path(scratch, "ks_test_gridwise.rds"))
saveRDS(existing, file.path(scratch, "distribution_agreement_index_gridwise.rds"))
sys.source(script, env)
scores <- readRDS(file.path(scratch, "grid_product_role_scores.rds"))
cells <- readRDS(file.path(scratch, "grid_product_match_summary.rds"))
score_names <- grep("^score_", names(scores), value = TRUE)
stopifnot(length(score_names) == 5L, nrow(scores) == 15L,
  all(scores[product_present == TRUE, unlist(.SD), .SDcols = score_names] %in% 0:1),
  all(is.na(unlist(scores[product_present == FALSE, ..score_names]))))
# Full-precision quartiles, inclusive central boundaries, and missing-product NA.
stopifnot(cells[lon == 1, mean_et_q25] == 1,
  cells[lon == 1, mean_et_q75] == 3,
  scores[lon == 1 & dataset == "a", score_mean_below_q25] == 1L,
  scores[lon == 1 & dataset == "e", score_mean_above_q75] == 1L,
  all(scores[lon == 1 & dataset %in% c("b", "c", "d"), score_mean_central] == 1L),
  cells[lon == 3, mean_et_q25] == .003, cells[lon == 3, mean_et_q75] == .005)
# Counts are directed from each product, without self-matches.
stopifnot(scores[lon == 1 & dataset == "a", N_product_matches] == 4L,
  all(scores[lon == 1 & dataset != "a", N_product_matches] == 1L),
  cells[lon == 1, mean_product_matches] == 1.6,
  cells[lon == 1, mean_product_match_ratio_pct] == 40,
  scores[lon == 1 & dataset == "a", product_match_ratio_pct] == 100,
  scores[lon == 1 & dataset == "a", score_match_at_or_above_average] == 1L,
  all(scores[lon == 1 & dataset != "a", score_match_below_average] == 1L))
# Equal-to-average is in the upper score, even at 0% or 100% matching.
stopifnot(cells[lon == 2, mean_product_match_ratio_pct] == 100,
  cells[lon == 3, mean_product_match_ratio_pct] == 0,
  all(scores[product_present & lon %in% c(2, 3), score_match_at_or_above_average] == 1L),
  all(scores[product_present & lon %in% c(2, 3), score_match_below_average] == 0L),
  all(scores[lon == 2 & product_present, N_peer_comparisons] == 3L),
  all(scores[lon != 2, N_peer_comparisons] == 4L))
# Incomplete peer graphs must not silently produce a misleading 100% ratio.
saveRDS(pairs[-1], file.path(scratch, "ks_test_gridwise.rds"))
result <- tryCatch(sys.source(script, env), error = identity)
stopifnot(inherits(result, "error"), grepl("one finite test for every pair", conditionMessage(result)))
cat("Passed: five binary scores; quartile boundaries and precision; product-perspective counts; 12/13-style variable coverage; equality; missing products; incomplete comparisons.\n")
