# Figure 7: signed ET differences for six selected basin pairs ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
example_file <- "projects/partition_evap/figures_manuscript/basin_examples.csv"
excluded_example_products <- "etmonitor" # Selection only; no global ensemble change.

# Map settings ----
cell_size <- 0.25
map_padding <- 0.5
et_breaks <- c(0, 10, 50, 100, 200, 500, Inf)
et_signed_labels <- c("<-500", "-500 to <-200", "-200 to <-100",
                       "-100 to <-50", "-50 to <-10", "-10 to 10",
                       ">10-50", ">50-100", ">100-200", ">200-500", ">500")
et_signed_cols <- setNames(c(
  "#7F2704", "#A63603", "#D94801", "#F16913", "#FDAE6B", "#F2F2F2",
  "#BDD7E7", "#6BAED6", "#3182BD", "#08519C", "#08306B"
), et_signed_labels)
examples <- fread(example_file, colClasses = c(ma_basin = "character"))
stopifnot(!any(examples$product_a %in% excluded_example_products),
          !any(examples$product_b %in% excluded_example_products))
pair_summary <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
                                                "basin_product_pair_summary.rds")))
# Select the requested product pairs ----
examples <- copy(examples)
pair_summary <- copy(pair_summary)
examples[, ma_basin := as.character(ma_basin)]
pair_summary[, ma_basin := as.character(ma_basin)]
examples[, `:=`(product_1 = pmin(product_a, product_b), product_2 = pmax(product_a, product_b))]
pair_summary[, `:=`(product_1 = pmin(as.character(dataset.x), as.character(dataset.y)),
              product_2 = pmax(as.character(dataset.x), as.character(dataset.y)))]
stopifnot(!anyDuplicated(pair_summary[, .(ma_basin, product_1, product_2)]),
          !anyDuplicated(examples[, .(ma_basin, product_1, product_2)]),
          all(examples$product_a != examples$product_b))
selected <- merge(examples, pair_summary, by = c("ma_basin", "product_1", "product_2"), all.x = TRUE)
stopifnot(nrow(selected) == nrow(examples), all(selected$both_retained %in% TRUE),
          all(!is.na(selected$dataset.x)), all(!is.na(selected$dataset.y)))
selected[, aggregated_sym_rel_diff := fifelse(
  is.finite(net_difference) & is.finite(pair_mean_et) & pair_mean_et > 0,
  net_difference / pair_mean_et, NA_real_)]
setorder(selected, panel_order)
selected_pairs <- selected
# Grid data ----
# Load the global pairwise file once, selecting only the required cells/pairs.
agreement_grid <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "dataset_agreement_grid_wise.rds"
)))
agreement_grid[, ma_basin := as.character(ma_basin)]
grid_lookup <- agreement_grid[
  ma_basin %in% selected_pairs$ma_basin & is.finite(area) & area > 0,
  .(lon, lat, ma_basin)
]
stopifnot(!anyDuplicated(grid_lookup[, .(lon, lat)]))
query_grid <- merge(
  grid_lookup, selected_pairs[, .(ma_basin, dataset.x, dataset.y)],
  by = "ma_basin", allow.cartesian = TRUE
)
diff_pp <- as.data.table(readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "product_pair_difference_gridwise.rds"
)))
if (!identical(attr(diff_pp, "sym_rel_diff_definition"), "cellwise_pair_mean") ||
    !all(c("evap_mean.x", "evap_mean.y") %in% names(diff_pp))) {
  stop("Regenerate product_pair_difference_gridwise.rds with the current 07f script.")
}
pair_grid <- diff_pp[
  query_grid, on = .(lon, lat, dataset.x, dataset.y), nomatch = 0,
  .(ma_basin = i.ma_basin, lon, lat, dataset.x, dataset.y,
    evap_mean.x, evap_mean.y, et_delta, abs_et_delta, pair_mean_et, sym_rel_diff)
]
rm(diff_pp, query_grid, agreement_grid)
pair_grid <- pair_grid[
  is.finite(evap_mean.x) & is.finite(evap_mean.y) &
    is.finite(et_delta) & is.finite(abs_et_delta) & is.finite(pair_mean_et)
]
stopifnot(!anyDuplicated(pair_grid[
  , .(ma_basin, lon, lat, dataset.x, dataset.y)
]))
mapped_pairs <- unique(pair_grid[, .(ma_basin, dataset.x, dataset.y)])
stopifnot(nrow(mapped_pairs) == nrow(selected_pairs))

basins <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
basins <- st_transform(basins, 4326)
basins$BasinID <- as.character(basins$BasinID)
stopifnot(!anyDuplicated(basins$BasinID), all(selected_pairs$ma_basin %in% basins$BasinID))
# Signed difference maps ----
metric <- "signed"
plots <- list()
for (i in seq_len(nrow(selected_pairs))) {
  pair_info <- selected_pairs[i]
  pair <- copy(pair_grid[ma_basin == pair_info$ma_basin &
    dataset.x == pair_info$dataset.x & dataset.y == pair_info$dataset.y])
  stopifnot(nrow(pair) > 0)
  # Selection is unordered; the requested product A fixes the subtraction sign.
  if (as.character(pair_info$product_a) != as.character(pair_info$dataset.x)) {
    pair[, et_delta := -et_delta]
  }
  magnitude_class <- cut(abs(pair$et_delta), breaks = et_breaks,
                          labels = FALSE, include.lowest = TRUE)
  pair[, value := factor(6L + sign(et_delta) * (magnitude_class - 1L),
    levels = seq_along(et_signed_labels), labels = et_signed_labels)]
  basin <- basins[basins$BasinID == pair_info$ma_basin, ]
  bounds <- st_bbox(basin)
  x_limits <- c(bounds[["xmin"]], bounds[["xmax"]]) + c(-1, 1) * map_padding
  y_limits <- c(bounds[["ymin"]], bounds[["ymax"]]) + c(-1, 1) * map_padding
  plots[[i]] <- ggplot() +
    geom_tile(data = pair, aes(lon, lat, fill = value),
      width = cell_size, height = cell_size) +
    geom_sf(data = basin, fill = NA, colour = "gray20", linewidth = .4) +
    coord_sf(xlim = x_limits, ylim = y_limits, expand = FALSE) +
    scale_fill_manual(values = et_signed_cols, drop = TRUE, na.translate = FALSE,
      na.value = "gray85", name = "ET difference A - B (mm/year)") +
    labs(x = NULL, y = NULL,
      title = paste0(pair_info$basin_name, " (", pair_info$ma_basin, ")"),
      subtitle = paste0("A: ", pair_info$product_a, "    B: ", pair_info$product_b)) +
    theme_map_fig5 + theme(legend.position = "bottom",
      plot.title = element_text(size = 10, face = "bold"),
      plot.subtitle = element_text(size = 8),
      legend.title = element_text(size = 9, margin = margin(b = 10)),
      legend.text = element_text(size = 8),
      legend.spacing.y = unit(3, "mm"), legend.margin = margin(8, 6, 8, 6))
}

# Common legend includes classes present in any selected basin.
present <- unique(unlist(lapply(plots, function(p) as.character(p$layers[[1]]$data$value))))
present <- names(et_signed_cols)[names(et_signed_cols) %in% present]
legend <- bottom_legend(plots[[1]] + scale_fill_manual(
  values = et_signed_cols, limits = present, drop = FALSE, na.translate = FALSE,
  name = "ET difference A - B (mm/year)",
  guide = guide_legend(nrow = 2, byrow = TRUE, title.position = "top", title.hjust = .5)))
body <- ggarrange(plotlist = lapply(plots, function(p) p + theme(legend.position = "none")),
                  ncol = 3, nrow = ceiling(length(plots) / 3),
                  labels = letters[seq_along(plots)], align = "hv")
figure <- cowplot::plot_grid(body, cowplot::ggdraw(legend), ncol = 1, rel_heights = c(1, .15))
save_manuscript_figure(figure, file.path(paths$main, "fig7_basin_examples"),
                       c(figure_widths, 26))
fwrite(selected_pairs, file.path(paths$data, "fig7_selected_basin_pairs.csv"))

# Statistics document ----
# Export the values formerly printed below the maps, in the same panel order.
statistics <- selected_pairs[, .(
  panel = letters[panel_order], basin = basin_name, basin_id = ma_basin,
  product_a, product_b,
  basin_difference_percent = 100 * aggregated_sym_rel_diff,
  median_grid_cell_difference_percent = 100 * median_sym_rel_diff,
  area_above_20_percent = 100 * large_difference_fraction,
  spatial_compensation_percent = 100 * compensation
)]
fwrite(statistics, file.path(paths$data, "fig7_basin_example_statistics.csv"))
table_display <- statistics[, .(
  Basin = paste0(panel, "  ", basin, " (", basin_id, ")"),
  `Product A` = product_a, `Product B` = product_b,
  `Basin difference (%)` = sprintf("%.1f", basin_difference_percent),
  `Median grid-cell difference (%)` = sprintf("%.1f", median_grid_cell_difference_percent),
  `Area with difference >20% (%)` = sprintf("%.0f", area_above_20_percent),
  `Spatial compensation (%)` = sprintf("%.0f", spatial_compensation_percent)
)]
# A standalone HTML document keeps the server export editable without new packages.
html_cells <- as.matrix(table_display)
html_cells <- gsub("&", "&amp;", html_cells, fixed = TRUE)
html_cells <- gsub("<", "&lt;", html_cells, fixed = TRUE)
html_cells <- gsub(">", "&gt;", html_cells, fixed = TRUE)
html_headers <- gsub(">", "&gt;", names(table_display), fixed = TRUE)
html_rows <- apply(html_cells, 1, function(x) paste0("<tr><td>", paste(x, collapse = "</td><td>"), "</td></tr>"))
writeLines(c(
  '<!doctype html><html lang="en"><head><meta charset="utf-8">',
  '<title>Figure 7 basin pair statistics</title>',
  '<style>body{font-family:Arial,sans-serif;margin:32px;color:#222;line-height:1.4}h1{font-size:20px}table{border-collapse:collapse;width:100%;font-size:13px}th,td{border:1px solid #d9d9d9;padding:10px}th{background:#eee;text-align:left}td:nth-child(n+4){text-align:right}.notes{font-size:13px;max-width:1000px}</style></head><body>',
  '<h1>Figure 7 basin pair statistics</h1>',
  '<p>Both products in each pair are within 10% of the basin water-balance ET estimate.</p>',
  paste0('<table><thead><tr><th>', paste(html_headers, collapse = '</th><th>'), '</th></tr></thead><tbody>'),
  html_rows, '</tbody></table><div class="notes">',
  '<p><b>Basin difference:</b> absolute difference between area-weighted product means, divided by their mean.</p>',
  '<p><b>Median grid-cell difference:</b> area-weighted median of the grid-cell symmetric relative differences.</p>',
  '<p><b>Area with difference &gt;20%:</b> fraction of valid basin area exceeding a 20% symmetric relative difference.</p>',
  '<p><b>Spatial compensation:</b> percentage of gross absolute ET difference cancelled when aggregated across the basin; this is not an area fraction.</p>',
  '</div></body></html>'
), file.path(paths$data, "fig7_basin_example_statistics.html"))
