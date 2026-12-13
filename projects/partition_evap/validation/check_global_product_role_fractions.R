# Synthetic checks: area weighting, missing products, partitions and ties ------
library(data.table)
repo <- Sys.getenv("ITHACA_REPO_ROOT", ".")
env <- new.env(parent = globalenv())
env$source <- function(...) invisible(NULL)
env$ANALYSIS_DATASETS <- letters[1:3]
scratch <- tempfile("role_area_checks_")
dir.create(scratch)
env$PATH_SAVE_PARTITION_EVAP <- scratch
env$PATH_SAVE_PARTITION_EVAP_TABLES <- file.path(scratch, "tables")
x <- CJ(lon = 1:4, lat = 0, dataset = env$ANALYSIS_DATASETS)
x[, `:=`(area = c(1, 3, 6, 10)[lon], product_present = !(dataset == "b" & lon == 4))]
x[, `:=`(score_mean_below_q25 = as.integer(lon == 3),
  score_mean_above_q75 = as.integer(lon == 4), score_mean_central = as.integer(lon <= 2),
  score_match_below_average = as.integer(lon <= 2), score_match_at_or_above_average = as.integer(lon > 2))]
x[dataset == "b", `:=`(score_mean_below_q25 = as.integer(lon == 1),
  score_mean_above_q75 = as.integer(lon == 2), score_mean_central = as.integer(lon == 3),
  score_match_below_average = 1L, score_match_at_or_above_average = 0L)]
roles <- grep("^score_", names(x), value = TRUE)
x[product_present == FALSE, (roles) := NA_integer_]
saveRDS(x, file.path(scratch, "grid_product_role_scores.rds"))
sys.source(file.path(repo, "projects/partition_evap/analysis/27_global_product_role_fractions.R"), env)
y <- readRDS(file.path(scratch, "global_product_role_area_fractions.rds"))
stopifnot(nrow(y) == 15L,
  y[dataset == "a" & score == "score_mean_central", area_fraction_pct] == 20,
  y[dataset == "b" & score == "score_mean_central", area_fraction_pct] == 60,
  all(y[dataset == "b", assessed_area] == 10), all(y[dataset == "a", assessed_area] == 20),
  all(y[dataset == "b", assessed_domain_pct] == 50),
  y[dataset == "b" & score == "score_mean_central", rank] == 1,
  all(y[dataset %in% c("a", "c") & score == "score_mean_central", rank] == 2),
  all(y[dataset %in% c("a", "c") & score == "score_mean_below_q25", rank] == 1),
  y[dataset == "b" & score == "score_mean_below_q25", rank] == 3,
  y[dataset == "b" & score == "score_match_below_average", area_fraction_pct] == 100,
  y[dataset == "b" & score == "score_match_at_or_above_average", area_fraction_pct] == 0)
cat("Passed: area-weighted fractions, missing-product denominators, complementary categories, descending ranks and ties.\n")
