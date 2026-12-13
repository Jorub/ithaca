# Figure 3: agreement patterns and transitions at 8 degrees ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
aggregation_scales <- 8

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
                        guide = guide_legend(nrow = 1, byrow = TRUE)) +
      scale_y_continuous(breaks = seq(-60, 60, 30)) +
      coord_sf(ylim = c(-70, 90), expand = FALSE) +
      labs(x = NULL, y = NULL, title = map_title) +
      theme_map_leg + theme(legend.position = "bottom")
  }
  panels[[as.character(scale)]] <- c(scale_plots,
    list(magnitude_data = mag, distribution_data = dist))
}

# Figure layout ----
panels <- panels[[1]]
pattern_plots <- list(panels$magnitude, panels$distribution)
transition_plots <- list(panels$magnitude_transition, panels$distribution_transition)
pattern_legend <- bottom_legend(pattern_plots[[1]])
transition_legend <- bottom_legend(transition_plots[[1]])
pattern_row <- ggarrange(plotlist = lapply(pattern_plots,
  function(p) p + theme(legend.position = "none")), ncol = 2, labels = c("a", "b"), align = "hv", font.label = list(size = 14 * manuscript_font_scale, face = "bold"))
pattern_row <- cowplot::plot_grid(pattern_row, cowplot::ggdraw(pattern_legend),
                                 ncol = 1, rel_heights = c(1, .09))
transition_row <- ggarrange(plotlist = lapply(transition_plots,
  function(p) p + theme(legend.position = "none")), ncol = 2, labels = c("c", "d"), align = "hv", font.label = list(size = 14 * manuscript_font_scale, face = "bold"))
transition_row <- cowplot::plot_grid(transition_row, cowplot::ggdraw(transition_legend),
                                    ncol = 1, rel_heights = c(1, .09))
fig3 <- ggarrange(pattern_row, transition_row, ncol = 1, heights = c(1, 1))
save_manuscript_figure(fig3, file.path(paths$main, "fig3_scale_persistence"),
                       c(figure_widths, 24))
