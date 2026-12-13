# Overview: local agreement among water-balance-retained product pairs ----
library(data.table)
library(sf)

source("source/partition_evap.R")
source("source/partition_evap_graphics.R")

# Configuration ----
wb_tolerance <- 0.10
gap_threshold_pp <- 10
large_difference_threshold <- 0.20
joint_area_limit <- 0.20
area_limits <- 0.20
output_folder <- paste0(PATH_SAVE_PARTITION_EVAP_FIGURES,
                        "exploratory/basin_filtering_overview/")
# Only absorb machine-scale arithmetic error at strict/inclusive boundaries.
gap_tolerance_pp <- 100 * .Machine$double.eps
area_tolerance <- 10 * .Machine$double.eps

# Compact inputs from 11g; no global grid data or 11i selection ----
pair_summary <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "basin_product_pair_summary.rds"
)))
product_status <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "basin_pair_product_status.rds"
)))
ma_sf <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
stopifnot(
  isTRUE(all.equal(attr(pair_summary, "wb_tolerance"), wb_tolerance)),
  isTRUE(all.equal(attr(product_status, "wb_tolerance"), wb_tolerance))
)
if (!"large_difference_fraction" %in% names(pair_summary) ||
    !isTRUE(all.equal(attr(pair_summary, "large_difference_threshold"),
                      large_difference_threshold))) {
  stop("Rerun 11g to calculate area with pairwise difference >20%.")
}
pair_summary[, ma_basin := as.character(ma_basin)]
product_status[, ma_basin := as.character(ma_basin)]
ma_sf$BasinID <- as.character(ma_sf$BasinID)
stopifnot(
  !anyDuplicated(product_status[, .(ma_basin, dataset)]),
  !anyDuplicated(pair_summary[, .(
    ma_basin, product_1 = pmin(as.character(dataset.x), as.character(dataset.y)),
    product_2 = pmax(as.character(dataset.x), as.character(dataset.y))
  )]),
  all(pair_summary$dataset.x != pair_summary$dataset.y),
  !anyDuplicated(ma_sf$BasinID),
  all(product_status$ma_basin %in% ma_sf$BasinID)
)

# Every retained combination counts once, with equal weight across pairs.
retained_pairs <- copy(pair_summary[both_retained %in% TRUE])
retention_x <- product_status[, .(ma_basin, dataset.x = dataset,
                                  retained_x_check = retained)]
retention_y <- product_status[, .(ma_basin, dataset.y = dataset,
                                  retained_y_check = retained)]
retained_pairs <- merge(retained_pairs, retention_x,
                        by = c("ma_basin", "dataset.x"), all.x = TRUE)
retained_pairs <- merge(retained_pairs, retention_y,
                        by = c("ma_basin", "dataset.y"), all.x = TRUE)
stopifnot(all(retained_pairs$retained_x_check %in% TRUE),
          all(retained_pairs$retained_y_check %in% TRUE))
retained_pairs[, c("retained_x_check", "retained_y_check") := NULL]
retained_pairs[, aggregated_sym_rel_diff := fifelse(
  is.finite(net_difference) & net_difference >= 0 &
    is.finite(pair_mean_et) & pair_mean_et > 0,
  net_difference / pair_mean_et, NA_real_
)]
retained_pairs[, gap_pp :=
                 100 * abs(median_sym_rel_diff - aggregated_sym_rel_diff)]
# Use one common assessable-pair denominator for the map and both criteria.
# Missing metrics are unavailable, not failed criteria; retain their counts.
retained_pairs[, assessable :=
                 is.finite(gap_pp) & is.finite(median_sym_rel_diff) &
                 median_sym_rel_diff >= 0 & is.finite(large_difference_fraction) &
                 large_difference_fraction >= 0 & large_difference_fraction <= 1]
retained_pairs[, gap_pass :=
                 assessable & gap_pp < gap_threshold_pp - gap_tolerance_pp]
retained_pairs[, joint_pass :=
                 gap_pass & large_difference_fraction <= joint_area_limit + area_tolerance]
pair_counts <- retained_pairs[, .(
  N_retained_pairs = .N,
  N_assessable_pairs = sum(assessable),
  N_gap_pass = sum(gap_pass, na.rm = TRUE),
  N_joint_pass = sum(joint_pass, na.rm = TRUE)
), .(ma_basin)]
for (area_limit in area_limits) {
  count_column <- paste0("N_area_", 100 * area_limit)
  area_counts <- retained_pairs[, .(N_pass = sum(
    assessable & large_difference_fraction <= area_limit + area_tolerance,
    na.rm = TRUE
  )), .(ma_basin)]
  pair_counts[area_counts, on = "ma_basin", (count_column) := i.N_pass]
}

# Include all basins, including those without an assessable retained pair.
basin_names <- as.data.table(st_drop_geometry(ma_sf))[
  , .(ma_basin = BasinID, basin_name = Name)
]
retained_counts <- product_status[, .(
  N_products = .N, N_retained = sum(retained)
), .(ma_basin)]
basin_summary <- merge(basin_names, retained_counts, by = "ma_basin", all.x = TRUE)
basin_summary <- merge(basin_summary, pair_counts, by = "ma_basin", all.x = TRUE)
count_columns <- c("N_retained_pairs", "N_assessable_pairs", "N_gap_pass",
                   "N_joint_pass", paste0("N_area_", 100 * area_limits))
for (count_column in count_columns) {
  set(basin_summary, which(is.na(basin_summary[[count_column]])), count_column, 0L)
}
basin_summary[, `:=`(
  N_possible_pairs = N_retained * (N_retained - 1) / 2,
  N_unassessable_pairs = N_retained * (N_retained - 1) / 2 - N_assessable_pairs,
  proportion_gap = fifelse(N_assessable_pairs > 0,
                           N_gap_pass / N_assessable_pairs, NA_real_),
  proportion_joint = fifelse(N_assessable_pairs > 0,
                             N_joint_pass / N_assessable_pairs, NA_real_)
)]
stopifnot(all(basin_summary$N_retained_pairs <= basin_summary$N_possible_pairs,
              na.rm = TRUE))
area_proportion_columns <- paste0("proportion_area_", 100 * area_limits)
for (area_index in seq_along(area_limits)) {
  basin_summary[, (area_proportion_columns[area_index]) := fifelse(
    N_assessable_pairs > 0,
    get(paste0("N_area_", 100 * area_limits[area_index])) / N_assessable_pairs,
    NA_real_
  )]
}
setorder(basin_summary, ma_basin)

# Sort the grouped barplot by the proportion meeting both map criteria.
# Keep the gap proportion as a tie-breaker; gray basins go last.
basin_order <- basin_summary[order(
  is.na(proportion_joint), -proportion_joint, -proportion_gap,
  as.integer(ma_basin), na.last = TRUE
), ma_basin]
basin_summary[, basin_plot := factor(ma_basin, levels = basin_order)]
basin_labels <- setNames(
  paste0(basin_summary$basin_name, " (", basin_summary$ma_basin, ")"),
  basin_summary$ma_basin
)
criterion_columns <- c("proportion_gap", area_proportion_columns)
criterion_bars <- melt(
  basin_summary, id.vars = c("ma_basin", "basin_plot"),
  measure.vars = criterion_columns,
  variable.name = "criterion", value.name = "proportion"
)
criterion_labels <- c("Similar basin and grid-cell differences",
                       "Limited extent of large grid-cell differences")
criterion_bars[, criterion := factor(criterion,
                                     levels = criterion_columns, labels = criterion_labels)]
criterion_cols <- setNames(c("#4D648D", "#D99543"), criterion_labels)
unassessable <- copy(basin_summary[N_assessable_pairs == 0])
unassessable[, status := fifelse(N_retained %in% 1,
                                "One retained product", "Not assessable")]
status_levels <- c("One retained product", "Not assessable")
status_cols <- c("One retained product" = "gray70", "Not assessable" = "gray45")
status_breaks <- status_levels[status_levels %in% unassessable$status]

# a: Joint criterion, expressed as a proportion of assessable retained pairs.
map_data <- merge(ma_sf[, c("BasinID", "Name")], basin_summary,
                  by.x = "BasinID", by.y = "ma_basin", all.x = TRUE)
map_levels <- c("0%", ">0-20%", ">20-40%", ">40-60%", ">60-80%",
                 ">80-100%", "One retained product", "Not assessable")
map_data$joint_class <- as.character(cut(
  map_data$proportion_joint, breaks = c(-Inf, 0, .2, .4, .6, .8, 1),
  labels = map_levels[seq_len(6)]
))
map_data$joint_class[is.na(map_data$joint_class)] <- "Not assessable"
map_data$joint_class[map_data$N_retained %in% 1] <- "One retained product"
map_data$joint_class <- factor(map_data$joint_class, levels = map_levels)
map_cols <- setNames(c("#F2F2F2", "#DEEBF7", "#C6DBEF", "#9ECAE1",
                        "#4292C6", "#08519C", "gray70", "gray45"), map_levels)
# Only show unavailable pair data in the legend when such a basin exists.
map_breaks <- map_levels[map_levels != "Not assessable" |
                          any(map_data$joint_class == "Not assessable")]
fig_map <- ggplot() +
                                  geom_sf(data = world_no_antarctica,
                                          fill = "gray95", colour = "gray80", linewidth = .2) +
                                  geom_sf(data = map_data, aes(fill = joint_class),
                                          colour = "gray45", linewidth = .25) +
                                  scale_fill_manual(values = map_cols, limits = map_levels, breaks = map_breaks, drop = FALSE,
                                                    name = "Basin-grid consistency\nbetween products (%)",
                                                    guide = guide_legend(nrow = 2, byrow = TRUE)) +
                                  scale_y_continuous(breaks = seq(-60, 60, 30)) +
                                  coord_sf(ylim = c(-70, 90), expand = FALSE) +
                                  labs(x = NULL, y = NULL, title = "a") +
                                  theme_map_fig5 + theme(legend.position = "bottom")
                                
                                bar_theme <- theme_fig5 + theme(
                                  panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
                                  legend.position = "bottom", plot.title = element_text(face = "bold", size = 11)
                                )
                                # Gray columns indicate unavailable comparisons, rather than zero passes.
                                fig_criteria <- ggplot(criterion_bars, aes(basin_plot)) +
                                  geom_col(data = unassessable, aes(y = 1, fill = status), width = .8) +
                                  geom_col(data = criterion_bars[is.finite(proportion)],
                                           aes(y = proportion, fill = criterion),
                                           position = position_dodge(width = .85), width = .8) +
                                  geom_hline(yintercept = c(.25, .5, .75), colour = "gray45",
                                             linetype = "dashed", linewidth = .3) +
                                  scale_fill_manual(values = c(criterion_cols, status_cols),
                                                    limits = c(criterion_labels, status_levels),
                                                    breaks = c(criterion_labels, status_breaks),
                                                    drop = FALSE, name = NULL,
                                                    guide = guide_legend(ncol = 1)) +
                                  scale_x_discrete(labels = basin_labels, drop = FALSE) +
                                  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .25),
                                                     labels = scales::label_percent(accuracy = 1),
                                                     expand = expansion(mult = c(0, .03))) +
                                  labs(x = "Basin", y = "Proportion of\nretained pairs",
                                       title = "b  Agreement among retained product pairs") +
                                  bar_theme + theme(axis.text.x = element_text(angle = 60, hjust = 1, size = 7))
                                fig_overview <- ggarrange(fig_map, fig_criteria,
                                                          ncol = 1, heights = c(1.5, 1.1), align = "v")
                                
                                # Save counts and pair-level membership for review and supporting tables.
                                settings <- list(wb_tolerance = wb_tolerance, gap_threshold_pp = gap_threshold_pp,
                                                 large_difference_threshold = large_difference_threshold,
                                                 joint_area_limit = joint_area_limit, area_limits = area_limits,
                                                 gap_definition = "absolute median minus aggregate, in pp",
                                                 denominator = "retained pairs with both difference metrics and valid area fraction")
                                attr(basin_summary, "criteria") <- settings
                                attr(retained_pairs, "criteria") <- settings
                                saveRDS(basin_summary, paste0(PATH_SAVE_PARTITION_EVAP,
                                                              "retained_pair_agreement_summary.rds"))
                                saveRDS(retained_pairs, paste0(PATH_SAVE_PARTITION_EVAP,
                                                               "retained_pair_agreement_pairs.rds"))
                                dir.create(PATH_SAVE_PARTITION_EVAP_TABLES, recursive = TRUE, showWarnings = FALSE)
                                fwrite(basin_summary, paste0(PATH_SAVE_PARTITION_EVAP_TABLES,
                                                             "retained_pair_agreement_summary.csv"))
                                dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
                                ggsave(file.path(output_folder, "retained_pair_agreement_overview.pdf"), fig_overview,
                                       width = figure_widths, height = 28, units = "cm",
                                       device = cairo_pdf, bg = "white")
                                ggsave(file.path(output_folder, "retained_pair_agreement_overview.png"), fig_overview,
                                       width = figure_widths, height = 28, units = "cm", dpi = 300, bg = "white")
                                