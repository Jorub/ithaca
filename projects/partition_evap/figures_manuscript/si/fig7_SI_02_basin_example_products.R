# Figure 7 SI 02: relative differences and mean ET for the selected basin pairs ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
cell_size <- 0.25
map_padding <- 0.5
relative_breaks <- c(0, 0.10, 0.20, 0.30, 0.40, 0.50, Inf)
relative_labels <- c("0-10%", ">10-20%", ">20-30%", ">30-40%", ">40-50%", ">50%")
relative_cols <- setNames(c("#F2F2F2", "#BDD7E7", "#6BAED6",
                            "#3182BD", "#08519C", "#08306B"), relative_labels)

inputs <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_pair_map_inputs.rds"))
selected_pairs <- copy(inputs$selected_pairs)
pair_grid <- inputs$example_grid
basins <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ma_basins_spatial.rds"))
basins <- st_transform(basins, 4326)
basins$BasinID <- as.character(basins$BasinID)
stopifnot(!anyDuplicated(basins$BasinID), all(selected_pairs$ma_basin %in% basins$BasinID))
# Six basins in columns; relative difference, product A and product B in rows.
# Mean ET uses one colour scale across both products and every basin.
et_limits <- c(0, ceiling(max(pair_grid$evap_mean.x, pair_grid$evap_mean.y) / 100) * 100)
stopifnot(et_limits[2] > 0)
plots <- list()
legends <- list()
for (metric in c("relative", "product_a", "product_b")) {
  for (i in seq_len(nrow(selected_pairs))) {
    pair_info <- selected_pairs[i]
    pair <- copy(pair_grid[ma_basin == pair_info$ma_basin &
      dataset.x == pair_info$dataset.x & dataset.y == pair_info$dataset.y])
    stopifnot(nrow(pair) > 0)
    if (metric == "relative") {
      pair[, value := cut(sym_rel_diff, breaks = relative_breaks,
                          labels = relative_labels, include.lowest = TRUE)]
      title <- paste0(pair_info$basin_name, " (", pair_info$ma_basin, ")")
      subtitle <- "Symmetric relative difference"
    } else if (metric == "product_a") {
      pair[, value := product_a_et]
      title <- NULL
      subtitle <- paste0("A: ", pair_info$product_a)
    } else {
      pair[, value := product_b_et]
      title <- NULL
      subtitle <- paste0("B: ", pair_info$product_b)
    }
    basin <- basins[basins$BasinID == pair_info$ma_basin, ]
    bounds <- st_bbox(basin)
    x_limits <- c(bounds[["xmin"]], bounds[["xmax"]]) + c(-1, 1) * map_padding
    y_limits <- c(bounds[["ymin"]], bounds[["ymax"]]) + c(-1, 1) * map_padding
    plot <- ggplot() +
      geom_tile(data = pair, aes(lon, lat, fill = value),
        width = cell_size, height = cell_size) +
      geom_sf(data = basin, fill = NA, colour = "gray20", linewidth = .04) +
      coord_sf(xlim = x_limits, ylim = y_limits, expand = FALSE) +
      scale_x_continuous(breaks = scales::breaks_pretty(n = 3)(x_limits)) +
      labs(x = NULL, y = NULL, title = title, subtitle = subtitle) +
      theme_map_fig5 + theme(legend.position = "bottom",
        plot.title = element_text(size = 10 * manuscript_font_scale, face = "bold"),
        plot.subtitle = element_text(size = 9 * manuscript_font_scale), axis.text = element_text(size = 7 * manuscript_font_scale),
        legend.title = element_text(size = 10 * manuscript_font_scale), legend.text = element_text(size = 9 * manuscript_font_scale))
    if (metric == "relative") {
      plot <- plot + scale_fill_manual(values = relative_cols, limits = relative_labels,
        drop = FALSE, na.translate = FALSE, na.value = "gray85",
        name = "Symmetric relative difference",
        guide = guide_legend(nrow = 1, title.position = "top", title.hjust = .5))
    } else {
      plot <- plot + scale_fill_viridis_c(limits = et_limits, na.value = "gray85",
        name = "Mean ET (mm/year)",
        guide = guide_colorbar(barwidth = unit(12, "cm"), barheight = unit(.4, "cm"),
          title.position = "top", title.hjust = .5))
    }
    if (i == 1 && metric != "product_b") legends[[metric]] <- bottom_legend(plot)
    plots[[length(plots) + 1L]] <- plot + theme(legend.position = "none")
  }
}
body <- ggarrange(plotlist = plots, ncol = nrow(selected_pairs), nrow = 3,
                  labels = c(letters[seq_len(nrow(selected_pairs))],
                             rep("", 2L * nrow(selected_pairs))), align = "hv", font.label = list(size = 14 * manuscript_font_scale, face = "bold"))
figure <- cowplot::plot_grid(body, cowplot::ggdraw(legends$relative),
  cowplot::ggdraw(legends$product_a), ncol = 1, rel_heights = c(1, .10, .10))
save_manuscript_figure(figure, file.path(paths$si, "fig7_SI_02_basin_example_products"), c(48, 30))
