# Figure 5: retained products and excluded water-balance deviations ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)
library(ggrepel)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
wb_tolerance <- .10
basin_group_file <- Sys.getenv("ITHACA_BASIN_GROUPS", unset = file.path(
  "projects", "partition_evap", "figures_manuscript", "basin_environment_groups.csv"
))
group_strip_labels <- basin_group_labels

# Product retention ----
products <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                           "basin_pair_product_status.rds")))
stopifnot(isTRUE(all.equal(attr(products, "wb_tolerance"), wb_tolerance)))
products[, ma_basin := as.character(ma_basin)]
stopifnot(!anyDuplicated(products[, .(ma_basin, dataset)]),
          all(is.finite(products$mean_RE)), all(!is.na(products$retained)))
basins <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
basins$BasinID <- as.character(basins$BasinID)
stopifnot(!anyDuplicated(basins$BasinID))
summary <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_product_retention_counts.rds"))
# Use the same six groups, retaining Figure 5's count-based order within groups.
stopifnot(file.exists(basin_group_file))
basin_groups <- fread(basin_group_file, colClasses = c(ma_basin = "character"))
stopifnot(!anyDuplicated(basin_groups$ma_basin),
  setequal(basin_groups$ma_basin, summary$ma_basin),
  !anyDuplicated(basin_groups$grouped_rank),
  all(basin_groups$group_code %in% names(group_strip_labels)))
setorder(basin_groups, grouped_rank)
group_definitions <- unique(basin_groups[, .(group_order, group_code, discussion_group)])
setorder(group_definitions, group_order)
group_code_levels <- group_definitions$group_code
summary <- merge(summary, basin_groups[, .(ma_basin, group_code, group_order,
  discussion_group, grouped_rank)], by = "ma_basin", all.x = TRUE)
# Preserve the original descending retained-count order, with basin ID for ties.
figure5_basin_order <- summary[order(group_order, is.na(N_retained),
  -N_retained, as.integer(ma_basin)), .(ma_basin, basin_name, group_code,
    discussion_group, group_order, N_retained)]
figure5_basin_order[, figure5_rank := .I]
basin_order <- figure5_basin_order$ma_basin
products <- merge(products, basin_groups[, .(ma_basin, group_code)],
  by = "ma_basin", all.x = TRUE)
products[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
  group_code = factor(group_code, levels = group_code_levels))]
summary[, `:=`(basin_plot = factor(ma_basin, levels = basin_order),
  group_code = factor(group_code, levels = group_code_levels))]
basin_labels <- setNames(paste0(summary$basin_name, " (", summary$ma_basin, ")"), summary$ma_basin)
frequency <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "product_water_balance_frequency.rds"))
dataset_order <- frequency[order(-N_within_10pct, dataset), dataset]
products[, dataset_plot := factor(dataset, levels = rev(dataset_order))]
# Retained-product map ----
map <- merge(basins, summary, by.x = "BasinID", by.y = "ma_basin", all.x = TRUE)
levels <- retained_count_levels
colours <- retained_count_colours
map$class <- cut(map$N_retained, c(-Inf, 0, 1, 3, 5, 7, Inf), labels = levels)
fig_retained_map <- ggplot() +
  geom_sf(data = world_no_antarctica, fill = "gray95", colour = "gray80", linewidth = .04) +
  geom_sf(data = map, aes(fill = class), colour = "gray45", linewidth = .04) +
  geom_label_repel(data = map, aes(label = BasinID, geometry = geometry),
    stat = "sf_coordinates", seed = 42, min.segment.length = 0,
    box.padding = .5, point.padding = .1, size = 2 * manuscript_font_scale,
    colour = "gray25", fill = "white", segment.colour = "gray35", max.overlaps = Inf) +
  scale_fill_manual(values = colours, limits = levels, drop = FALSE, na.value = "gray85",
    name = "Products within 10% of water balance",
    guide = guide_legend(nrow = 2, byrow = TRUE)) +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = FALSE) +
  labs(x = NULL, y = NULL, title = "a") + theme_map_fig5 +
  theme(legend.position = "left", plot.title = element_text(face = "bold"))

# Product-error heatmap ----
fig_retention_heatmap <- ggplot(products) +
  geom_tile(aes(basin_plot, dataset_plot, fill = mean_RE), colour = "white", linewidth = .2) +
  geom_tile(data = products[retained == TRUE],
    aes(basin_plot, dataset_plot, colour = "Within 10% of water balance"),
    fill = NA, linewidth = .65) +
  facet_grid(dataset_type ~ group_code, scales = "free", space = "free",
    labeller = labeller(group_code = group_strip_labels)) +
  scale_x_discrete(labels = basin_labels, drop = TRUE) +
  scale_fill_gradient2(low = fig5_col_low, mid = fig5_col_mid, high = fig5_col_high,
    midpoint = 0, limits = c(-.5, .5), oob = scales::squish,
    breaks = c(-.5, -.25, 0, .25, .5), labels = scales::label_percent(accuracy = 1),
    name = "Water balance error (%)",
    guide = guide_colorbar(barwidth = unit(10, "cm"), barheight = unit(.4, "cm"),
                          title.position = "top", title.hjust = .5, order = 2)) +
  scale_colour_manual(values = c("Within 10% of water balance" = "gray25"), name = NULL,
    guide = guide_legend(order = 1,
      override.aes = list(fill = NA, linewidth = .65))) +
  labs(x = NULL, y = "Products", title = "b") + theme_fig5 +
  theme(panel.grid = element_blank(), strip.text.y = element_text(angle = 0),
    strip.text.x = element_text(size = 8 * manuscript_font_scale, face = "bold"),
    panel.spacing.x = unit(2.5, "mm"),
    axis.text.x = element_text(size = 7 * manuscript_font_scale, angle = 60, hjust = 1),
    axis.ticks.x = element_blank(),
    legend.position = "bottom", legend.box = "horizontal",
    legend.box.just = "center", legend.spacing.x = unit(4, "mm"),
    legend.box.spacing = unit(1, "mm"), legend.box.margin = margin(0, 0, 0, 0),
    legend.margin = margin(0, 0, 0, 0), plot.margin = margin(5.5, 8, 0, 5.5),
    plot.title = element_text(face = "bold"))

# Excluded-product deviations ----
# Retained products are excluded from the denominator. Each bar spans 100
# percentage points, split below/above zero by the direction of deviation.
bars <- melt(summary, id.vars = c("ma_basin", "basin_plot", "group_code"), measure.vars = c("share_below", "share_above"),
  variable.name = "direction", value.name = "share")
bars[, direction := factor(direction, levels = c("share_below", "share_above"),
  labels = c("Below -10%", "Above +10%"))]
fig_excluded <- ggplot(bars[is.finite(share)], aes(basin_plot, share, fill = direction)) +
  geom_col(width = .8) + geom_hline(yintercept = 0, colour = "gray25", linewidth = .3) +
  geom_text(data = summary[N_excluded == 0], aes(basin_plot, 0, label = "0"),
    inherit.aes = FALSE, colour = "gray45", size = 2.5 * manuscript_font_scale) +
  facet_grid(cols = vars(group_code), scales = "free_x", space = "free_x") +
  scale_fill_manual(values = c("Below -10%" = fig5_col_low, "Above +10%" = fig5_col_high),
    labels = c("Below -10%" = "Underestimates water balance by >10%",
               "Above +10%" = "Overestimates water balance by >10%"),
    drop = FALSE, name = NULL) +
  scale_x_discrete(labels = basin_labels, drop = TRUE) +
  scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, .5),
    labels = function(x) scales::percent(abs(x), accuracy = 1)) +
  labs(x = "Basin", y = "Share of products",
    title = "c") +
  theme_fig5 + theme(legend.position = "bottom", panel.grid.major.x = element_blank(),
    strip.text.x = element_blank(), strip.background.x = element_blank(),
    panel.spacing.x = unit(2.5, "mm"),
    axis.text.x = element_text(angle = 60, hjust = 1, size = 7 * manuscript_font_scale),
    plot.title = element_text(face = "bold", size = 10 * manuscript_font_scale))

# Verify identical basin order within every group in both product panels.
for (panel in list(fig_retention_heatmap, fig_excluded)) {
  built <- ggplot_build(panel)
  for (i in seq_len(nrow(built$layout$layout))) {
    code <- as.character(built$layout$layout$group_code[i])
    scale_index <- built$layout$layout$SCALE_X[i]
    displayed_order <- built$layout$panel_scales_x[[scale_index]]$get_limits()
    stopifnot(identical(as.character(displayed_order),
      figure5_basin_order[group_code == code, ma_basin]))
  }
}

# Figure layout ----
# Align the heatmap and bars, including the heatmap's facet strips.
product_panels <- cowplot::align_plots(fig_retention_heatmap, fig_excluded,
                                      align = "v", axis = "lr")
fig5 <- ggarrange(fig_retained_map, product_panels[[1]], product_panels[[2]],
                  ncol = 1, heights = c(1, 1.5, .85))
save_manuscript_figure(fig5, file.path(paths$main, "fig5_water_balance_filtering"),
                       c(figure_widths, 34))
