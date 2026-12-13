# Two-sample KS p-values with a floating-point boundary correction ----
# R 4.3.2 can accumulate D = 1 + machine-scale roundoff and return NA.
# Retain stats::ks.test and its exact/asymptotic choice; only reevaluate this
# out-of-domain boundary at D = 1 using the same Smirnov distribution.
ks_pair_pvalue <- function(x, y) {
  result <- ks.test(x, y)
  if (!is.finite(result$p.value) && is.finite(result$statistic) &&
      result$statistic > 1 && result$statistic <= 1 + 100 * .Machine$double.eps) {
    x <- x[!is.na(x)]
    y <- y[!is.na(y)]
    result$p.value <- stats::psmirnov(1, sizes = c(length(x), length(y)),
      z = c(x, y), exact = result$exact, lower.tail = FALSE)
  }
  if (!is.finite(result$p.value) || result$p.value < 0 || result$p.value > 1) {
    stop("Non-finite or invalid KS p-value; inspect the paired annual samples.")
  }
  result$p.value
}

# Order environmental fingerprints by dominant joint agreement ---------------

make_environment_order <- function(joint_evap_agreement, group_name) {

  fp <- joint_evap_agreement[group %in% group_name,
                             .(
                               both_higher = sum(area_fraction[
                                 rel_dataset_agreement %in% higher &
                                   dist_dataset_agreement %in% higher
                               ], na.rm = TRUE),

                               both_lower = sum(area_fraction[
                                 rel_dataset_agreement %in% lower &
                                   dist_dataset_agreement %in% lower
                               ], na.rm = TRUE),

                               contrast_mag_higher = sum(area_fraction[
                                 rel_dataset_agreement %in% higher &
                                   dist_dataset_agreement %in% lower
                               ], na.rm = TRUE),

                               contrast_dist_higher = sum(area_fraction[
                                 rel_dataset_agreement %in% lower &
                                   dist_dataset_agreement %in% higher
                               ], na.rm = TRUE),

                               area_total = sum(area_agreement, na.rm = TRUE)
                             ),
                             by = environment
  ]

  spatial_cols <- c(
    "both_higher",
    "both_lower",
    "contrast_mag_higher",
    "contrast_dist_higher"
  )

  fp[, dominant_col := spatial_cols[max.col(.SD, ties.method = "first")],
     .SDcols = spatial_cols]

  fp[, dominant_value := apply(.SD, 1, max, na.rm = TRUE),
     .SDcols = spatial_cols]

  fp[, dominant_col := factor(
    dominant_col,
    levels = c(
      "both_higher",
      "both_lower",
      "contrast_mag_higher",
      "contrast_dist_higher"
    )
  )]

  setorder(fp, dominant_col, -dominant_value, -area_total, environment)

  fp[, environment]
}
