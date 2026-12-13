# Figure 3 SI 02: transitions all scales ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
aggregation_scales <- c(1, 2, 4, 8)

# Data and maps ----
scale_data <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "scale_agreement_context.rds"))
transition_cols <- c(Other = "#D9D9D9", Persistent = "#56B4E9", Emergent = "#006837", Lost = "#D55E00")
panels <- list()
for (scale in aggregation_scales) {
  data <- scale_data[[as.character(scale)]]
  mag <- data$magnitude_data
  dist <- data$distribution_data
  mag_plot <- data$plot_data$magnitude
  dist_plot <- data$plot_data$distribution
  mag_change <- data$plot_data$magnitude_transition
  dist_change <- data$plot_data$distribution_transition
  # Maps for this resolution ----
  plot_data <- list(magnitude = mag_plot, distribution = dist_plot,
                    magnitude_transition = mag_change, distribution_transition = dist_change)
  map_titles <- c(magnitude = "Magnitude agreement", distribution = "Distribution agreement",
                  magnitude_transition = "Magnitude transitions",
                  distribution_transition = "Distribution transitions")
  scale_plots <- list()
  for (metric in names(plot_data)) {
    data <- plot_data[[metric]]
    is_transition <- grepl("transition", metric)
    colours <- if (is_transition) transition_cols else color_agreement
    legend_title <- if (is_transition) "Higher agreement" else "Agreement"
    map_title <- paste0(map_titles[[metric]], ": ", scale, " degrees")
    scale_plots[[metric]] <- ggplot() +
      geom_tile(data = data, aes(lon, lat, fill = value), width = scale, height = scale) +
      geom_sf(data = world_no_antarctica, fill = NA, colour = "gray35", linewidth = .25) +
      scale_fill_manual(values = colours, limits = names(colours),
                        drop = FALSE, na.value = "transparent", na.translate = FALSE,
                        name = legend_title,
                        guide = guide_legend(nrow = 2, byrow = TRUE,
                          title.position = "top", title.hjust = .5)) +
      scale_y_continuous(breaks = seq(-60, 60, 30)) +
      coord_sf(ylim = c(-70, 90), expand = FALSE) +
      labs(x = NULL, y = NULL, title = map_title) +
      theme_map_leg + theme(
        legend.position = "bottom",
        axis.text = element_text(size = 16 * manuscript_font_scale),
        plot.title = element_text(size = 17 * manuscript_font_scale, face = "bold"),
        legend.title = element_text(size = 16 * manuscript_font_scale),
        legend.text = element_text(size = 16 * manuscript_font_scale)
      )
  }
  panels[[as.character(scale)]] <- c(scale_plots,
    list(magnitude_data = mag, distribution_data = dist))
}
plots <- unlist(lapply(panels, function(p) p[c("magnitude_transition", "distribution_transition")]), recursive = FALSE)
# Figure layout ----
legend <- bottom_legend(plots[[1]])
body <- ggarrange(plotlist = lapply(plots, function(p) p + theme(legend.position = "none")),
                  ncol = 2, nrow = ceiling(length(plots) / 2),
                  labels = letters[seq_along(plots)], align = "hv", font.label = list(size = 20 * manuscript_font_scale, face = "bold"))
figure <- cowplot::plot_grid(body, cowplot::ggdraw(legend), ncol = 1,
                             rel_heights = c(1, .14))
save_manuscript_figure(figure, file.path(paths$si, "fig3_SI_02_transitions_all_scales"), c(figure_widths, 38))
