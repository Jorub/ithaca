# Figure 4 comparison: agreement and products within 10% of water balance ----
library(data.table)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
output_file <- file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "exploratory",
                          "water_balance_acceptance", "agreement_accepted_product_counts")
metric_columns <- c("rel_da_higher", "sIQR", "dist_da_higher", "basin_match_ratio")
axis_labels <- c("Area fraction of higher magnitude agreement (%)", "Basin sIQR",
                 "Area fraction of higher distribution agreement (%)",
                 "Basin distribution match ratio (%)")
panel_labels <- c("d", "e", "f", "g")

# Prepared counts and agreement metrics; no estimates or models fitted here ----
accuracy <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "basin_accuracy_summary.rds"))
basins <- copy(as.data.table(accuracy$basins))
stopifnot(!anyDuplicated(basins$ma_basin),
          all(basins$N_within_tolerance >= 0 & basins$N_within_tolerance <= basins$N_products))
plot_data <- melt(basins, id.vars = c("ma_basin", "N_products", "N_within_tolerance"),
                  measure.vars = metric_columns, variable.name = "agreement_metric",
                  value.name = "agreement_value", variable.factor = FALSE)
plot_data[agreement_metric != "sIQR", agreement_value := 100 * agreement_value]
plot_data[, agreement_metric := factor(agreement_metric, levels = metric_columns)]

# One point per basin in each panel; axes repeat Figure 4d-g ----
count_theme <- theme_fig5 + theme(
  panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "gray90"),
  axis.title = element_text(size = 11 * manuscript_font_scale),
  axis.text = element_text(size = 10 * manuscript_font_scale),
  plot.title = element_text(face = "bold", size = 12 * manuscript_font_scale),
  plot.margin = margin(6, 12, 9, 6), legend.position = "none"
)
plots <- vector("list", length(metric_columns))
for (i in seq_along(metric_columns)) {
  plots[[i]] <- ggplot(plot_data[agreement_metric == metric_columns[i]],
                       aes(agreement_value, N_within_tolerance)) +
    geom_point(shape = 21, fill = "#0072B2", colour = "gray20",
                size = 2.7, stroke = .3, alpha = .8) +
    scale_y_continuous(breaks = 0:max(basins$N_products),
                       limits = c(0, max(basins$N_products)),
                       expand = expansion(mult = c(.025, .04))) +
    labs(x = axis_labels[i], y = if (i %% 2 == 1) "Products within 10%\nof water balance (n)" else NULL,
         title = panel_labels[i]) + count_theme
}
figure <- ggarrange(plotlist = plots, ncol = 2, nrow = 2, align = "hv")
save_manuscript_figure(figure, output_file, c(31, 24))
