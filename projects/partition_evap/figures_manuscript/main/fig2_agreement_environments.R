# Figure 2: agreement maps and environmental signatures ----
library(data.table)
library(sf)
library(stars)
library(raster)
library(tibble)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)


source("source/geo_functions.R", local = TRUE)
source("source/graphics.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
figure_height <- 36
# Four bars occupy 78% of each category interval, with narrow gaps within groups.
gradient_bar_width <- 0.18
gradient_bar_offsets <- c("Both lower" = -.30, "Both higher" = -.10,
                          "Magnitude higher" = .10, "Distribution higher" = .30)
joint_levels_short <- c("Both higher", "Both lower", "Distribution higher", "Magnitude higher")

# Prepared global agreement and environmental summaries ----------------------
context <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "global_agreement_summaries.rds"))
dataset_agreement_grid_wise <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "dataset_agreement_grid_wise.rds"))
dataset_agreement_grid_wise[, joint_agreement := context$joint_map_class]
agreement_levels <- c("Low", "Below average", "Average", "Above average", "High")
joint_levels <- levels(dataset_agreement_grid_wise$joint_agreement)

# Panel a: Magnitude agreement ----

## prep ----
to_plot_dt <- dataset_agreement_grid_wise[, .(lon, lat, rel_dataset_agreement,
                                              value = as.numeric(rel_dataset_agreement))
]

problem_to_val <- unique(
  to_plot_dt[, .(value, rel_dataset_agreement)]
)

problem_to_val[, rel_dataset_agreement := factor(rel_dataset_agreement,
                                                 levels = agreement_levels,
                                                 ordered = T)]

to_plot_stars <- to_plot_dt[, .(lon, lat, value)] %>%
  rasterFromXYZ(res = c(0.25, 0.25),
                crs = "+proj=longlat +datum=WGS84 +no_defs") %>%
  st_as_stars()

vals <- as.vector(to_plot_stars$value)

rel_vals <- problem_to_val[
  data.table(value = vals),
  on = "value",
  rel_dataset_agreement
]

to_plot_stars$rel_dataset_agreement <- array(
  factor(
    rel_vals,
    levels = agreement_levels
  ),
  dim = dim(to_plot_stars$value)
)

to_plot_stars$rel_dataset_agreement <- factor(
  to_plot_stars$rel_dataset_agreement,
  levels = agreement_levels
)


## plot ----
fig_a <- ggplot() +
  geom_stars(data = to_plot_stars,
             aes(fill = rel_dataset_agreement), linewidth = 0) +
  geom_sf(data = world_no_antarctica, fill = NA, color = "gray35") +
  scale_fill_manual(values = color_agreement,
                    breaks = agreement_levels,
                    limits = agreement_levels,
                    drop = FALSE,
                    na.value = "transparent",
                    na.translate = FALSE) +
  scale_color_manual(values = color_agreement,
                     guide = "none") +
  labs(x = NULL, y = NULL, fill = "",
       title = "Magnitude agreement") +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = F)+
  theme_map

# Panel b: distribution agreement ----
## prep ----
to_plot_dt <- dataset_agreement_grid_wise[, .(lon, lat, dist_dataset_agreement,
                                              value = as.numeric(dist_dataset_agreement))
]

problem_to_val <- unique(
  to_plot_dt[, .(value, dist_dataset_agreement)]
)

problem_to_val[, dist_dataset_agreement := factor(dist_dataset_agreement,
                                                  levels = agreement_levels,
                                                  ordered = T)]

to_plot_stars <- to_plot_dt[, .(lon, lat, value)] %>%
  rasterFromXYZ(res = c(0.25, 0.25),
                crs = "+proj=longlat +datum=WGS84 +no_defs") %>%
  st_as_stars()

vals <- as.vector(to_plot_stars$value)

rel_vals <- problem_to_val[
  data.table(value = vals),
  on = "value",
  dist_dataset_agreement
]

to_plot_stars$dist_dataset_agreement <- array(
  factor(
    rel_vals,
    levels = agreement_levels
  ),
  dim = dim(to_plot_stars$value)
)

to_plot_stars$dist_dataset_agreement <- factor(
  to_plot_stars$dist_dataset_agreement,
  levels = agreement_levels
)

## plot ----
fig_b <- ggplot() +
  geom_stars(data = to_plot_stars,
             aes(fill = dist_dataset_agreement), linewidth = 0) +
  geom_sf(data = world_no_antarctica, fill = NA, color = "gray35") +
  scale_fill_manual(values = color_agreement,
                    breaks = agreement_levels,
                    limits = agreement_levels,
                    drop = FALSE,
                    na.value = "transparent",
                    na.translate = FALSE) +
  scale_color_manual(values = color_agreement,
                     guide = "none") +
  labs(x = NULL, y = NULL, fill = "",
       title = "Distribution agreement") +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = F)+
  theme_map

# Panel c: joint agreement map ----
## prep ----
to_plot_dt <- dataset_agreement_grid_wise[, .(lon, lat, joint_agreement,
                                              value = as.numeric(joint_agreement))
]

problem_to_val <- unique(
  to_plot_dt[, .(value, joint_agreement)]
)

problem_to_val[, joint_agreement := factor(joint_agreement,
                                           levels = joint_agreement,
                                           ordered = T)]

to_plot_stars <- to_plot_dt[, .(lon, lat, value)] %>%
  rasterFromXYZ(res = c(0.25, 0.25),
                crs = "+proj=longlat +datum=WGS84 +no_defs") %>%
  st_as_stars()

vals <- as.vector(to_plot_stars$value)

rel_vals <- problem_to_val[data.table(value = vals),
                           on = "value",
                           joint_agreement
]

to_plot_stars$joint_agreement <- array(
  factor(
    rel_vals,
    levels = joint_levels
  ),
  dim = dim(to_plot_stars$value)
)

to_plot_stars$joint_agreement <- factor(
  to_plot_stars$joint_agreement,
  levels = joint_levels
)

## plot ----
fig_c <-  ggplot() +
  geom_stars(data = to_plot_stars,
             aes(fill = joint_agreement), linewidth = 0) +
  geom_sf(data = world_no_antarctica, fill = NA, color = "gray35") +
  scale_fill_manual(values = color_joint_agreement,
                    breaks = joint_levels ,
                    limits = joint_levels ,
                    drop = FALSE,
                    na.value = "transparent",
                    na.translate = FALSE) +
  labs(x = NULL, y = NULL, fill = "",
       title = "Joint magnitude and distribution agreement") +
  scale_y_continuous(breaks = seq(-60, 60, 30)) +
  coord_sf(ylim = c(-70, 90), expand = F)+
  theme_map

fig_c <- fig_c + theme(legend.position = "none")

# Panel c: area fraction inset ----
joint_area_stats <- context$joint_area_stats

### bar plot ----
bar_joint <- ggplot(
  joint_area_stats[!is.na(joint_agreement) & joint_agreement != "Average"],
  aes(x = joint_agreement, y = area_fraction * 100)
) +
  geom_bar(
    aes(fill = joint_agreement),
    stat = "identity",
    width = 0.7
  ) +
  geom_hline(
    yintercept = seq(0, 15, 5),
    color = "white",
    linewidth = 0.25
  ) +
  geom_text(
    aes(label = round(area_fraction * 100, digits = 1)),
    hjust = -0.15,
    size = 3 * manuscript_font_scale
  ) +
  scale_fill_manual(
    values = color_joint_agreement,
    guide = "none"
  ) +
  labs(
    x = NULL,
    y = NULL,
    title = "Area fraction (%)"
  ) +
  coord_flip() +
  theme_fig1+
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background = element_rect(fill = "transparent", colour = NA),
    plot.margin = unit(c(0.05, 0.05, 0.05, 0.05), "cm")
  )

# Panel d: environmental fingerprints ----
environments_select_higher <- context$fingerprints[[1]]
environments_select_lower <- context$fingerprints[[2]]
environments_select_q_higher <- context$fingerprints[[3]]
environments_select_d_higher <- context$fingerprints[[4]]
environments <- levels(environments_select_higher$environment)
environments_level <- c("Both higher", "Both lower", "Magnitude \nhigher", "Distribution \nhigher")

# Fingerprint matrix ----
## gg ----

fig_fingerprints <- ggplot()+
  geom_tile(data = environments_select_higher,
            aes(y = environment, x = x_pos, fill = area_fraction),
            width = 0.98, color = "gray80", linewidth = 0.25)+
  geom_text(
    data = environments_select_higher,
    aes(
      y = environment,
      x = x_pos,
      label = percent(area_fraction, accuracy = 1),
      colour = area_fraction > 0.55
    ),
    size = 3 * manuscript_font_scale,
    show.legend = FALSE
  ) +
  scale_fill_gradient(
    low = "white",
    high = "#4D648D",
    name = "High agreement",
    limits = c(0, 1),
    breaks = seq(0, 1, 0.25),
    labels = percent_format(accuracy = 1)
  )+
  ggnewscale::new_scale_fill() +
  geom_tile(data = environments_select_lower,
            aes(y = environment, x = x_pos, fill = area_fraction),
            width = 0.98, color = "gray80", linewidth = 0.25)+
  geom_text(
    data = environments_select_lower,
    aes(
      y = environment,
      x = x_pos,
      label = percent(area_fraction, accuracy = 1),
      colour = area_fraction > 0.55
    ),
    size = 3 * manuscript_font_scale,
    show.legend = FALSE
  ) +
  scale_fill_gradient(
    low = "white",
    high = "#A63A3A",
    name = "Low agreement",
    limits = c(0, 1),
    breaks = seq(0, 1, 0.25),
    labels = percent_format(accuracy = 1)
  )+
  ggnewscale::new_scale_fill() +
  geom_tile(data = environments_select_q_higher,
            aes(y = environment, x = x_pos, fill = area_fraction),
            width = 0.98, color = "gray80", linewidth = 0.25)+
  geom_text(
    data = environments_select_q_higher,
    aes(
      y = environment,
      x = x_pos,
      label = percent(area_fraction, accuracy = 1),
      colour = area_fraction > 0.55
    ),
    size = 3 * manuscript_font_scale,
    show.legend = FALSE
  ) +
  scale_fill_gradient(
    low = "white",
    high = unname(color_joint_agreement_short["Magnitude higher"]),
    name = "Contrasting agreement",
    limits = c(0, 1),
    breaks = seq(0, 1, 0.25),
    labels = percent_format(accuracy = 1)
  )+
  ggnewscale::new_scale_fill() +
  geom_tile(data = environments_select_d_higher,
            aes(y = environment, x = x_pos, fill = area_fraction),
            width = 0.98, color = "gray80", linewidth = 0.25)+
  geom_text(
    data = environments_select_d_higher,
    aes(
      y = environment,
      x = x_pos,
      label = percent(area_fraction, accuracy = 1),
      colour = area_fraction > 0.65
    ),
    size = 3 * manuscript_font_scale,
    show.legend = FALSE
  ) +
  scale_fill_gradient(
    low = "white",
    high = "#E2A374",
    name = "Contrasting agreement",
    limits = c(0, 1),
    breaks = seq(0, 1, 0.25),
    labels = percent_format(accuracy = 1)
  )+
  scale_x_continuous(
    breaks = 1:4,
    labels = environments_level
  ) +
  scale_y_discrete(limits = environments, expand = c(0, 0)) +

  scale_colour_manual(
    values = c(`FALSE` = "black", `TRUE` = "white"),
    guide = "none"
  ) +
  theme_fig4+
  theme(legend.position = "none")+
  labs(y = "Environment", x = NULL,
       title = "Environmental fingerprints of product agreement")

# Panels e-g: joint agreement across gradients ----
evap_quant_labels_v2 <- levels(context$et_gradient$evap_quant_v2)
elev_labels <- context$elevation_labels
lat_labels <- context$latitude_labels

## Evapotranspiration ----
joint_agreement <- copy(context$et_gradient)
joint_agreement[, x_base := as.numeric(evap_quant_v2)]
joint_agreement[, x_base := x_base + unname(gradient_bar_offsets[as.character(joint_agreement)])]

a_bottom <- ggplot(joint_agreement)+
  geom_col(aes(x = x_base, y = area_fraction, fill = joint_agreement),
           width = gradient_bar_width)+
  scale_fill_manual(values = color_joint_agreement_short,
                    limits = joint_levels_short,
                    breaks = joint_levels_short,
                    drop = FALSE, name = "Joint agreement")+
  scale_x_continuous(
    breaks = 1:5,
    labels = evap_quant_labels_v2,
    expand = expansion(mult = c(0.04, 0.04))
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    breaks = seq(0, 0.5, 0.2),
    limits = c(0, 0.55),
    expand = c(0, 0)
  ) +
  labs(
    x = "Evapotranspiration quantiles",
    y = "Area fraction (%)",
  ) +
  theme_fig3

## Elevation ----
joint_agreement <- copy(context$elevation_gradient)
joint_agreement[, x_base := as.numeric(elev_class)]
joint_agreement[, x_base := x_base + unname(gradient_bar_offsets[as.character(joint_agreement)])]

b_bottom <- ggplot(joint_agreement)+
  geom_col(aes(x = x_base, y = area_fraction, fill = joint_agreement),
           width = gradient_bar_width)+
  scale_fill_manual(values = color_joint_agreement_short,
                    limits = joint_levels_short,
                    breaks = joint_levels_short,
                    drop = FALSE, name = "Joint agreement")+
  scale_x_continuous(
    breaks = 1:6,
    labels = elev_labels,
    expand = expansion(mult = c(0.04, 0.04))
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    breaks = seq(0, 0.5, 0.2),
    limits = c(0, 0.55),
    expand = c(0, 0)
  ) +
  labs(
    x = "Elevation classes (m)",
    y = "Area fraction (%)",
  ) +
  theme_fig3 +
  theme(axis.text.x = element_text(angle = 25, vjust = 1, hjust = 1))

## Latitude ----
joint_agreement <- copy(context$latitude_gradient)
joint_agreement[, x_base := as.numeric(lat_classes)]
joint_agreement[, x_base := x_base + unname(gradient_bar_offsets[as.character(joint_agreement)])]

c_bottom <- ggplot(joint_agreement)+
  geom_col(aes(x = x_base, y = area_fraction, fill = joint_agreement),
           width = gradient_bar_width)+
  scale_fill_manual(values = color_joint_agreement_short,
                    limits = joint_levels_short,
                    breaks = joint_levels_short,
                    drop = FALSE, name = "Joint agreement")+
  scale_x_continuous(
    breaks = 1:5,
    labels = lat_labels,
    expand = expansion(mult = c(0.04, 0.04))
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    breaks = seq(0, 0.5, 0.2),
    limits = c(0, 0.55),
    expand = c(0, 0)
  ) +
  labs(
    x = expression("Latitude classes (" * degree * ")"),
    y = "Area fraction (%)",
  ) +
  theme_fig3

# Figure styling ----
panel_theme <- theme(
  plot.title = element_text(size = 11 * manuscript_font_scale, face = "bold", hjust = 0),
  plot.title.position = "plot",
  plot.subtitle = element_text(size = 9 * manuscript_font_scale, colour = "gray40"),
  plot.margin = margin(6, 8, 6, 8)
)

fig_a <- fig_a + labs(title = "a  Magnitude agreement") + panel_theme
fig_b <- fig_b + labs(title = "b  Distribution agreement") + panel_theme
fig_c <- fig_c +
  labs(title = "c  Joint magnitude and distribution agreement") +
  panel_theme

fig_fingerprints <- fig_fingerprints +
  labs(title = "d  Environmental fingerprints",
       subtitle = "Area fraction (%)", y = NULL) +
  panel_theme +
  theme(
    panel.border = element_blank(),
    panel.grid = element_blank(),
    axis.ticks = element_blank(),
    axis.text.x = element_text(size = 9 * manuscript_font_scale, colour = "gray25"),
    axis.text.y = element_text(size = 9 * manuscript_font_scale, colour = "gray25")
  )

gradient_theme <- panel_theme + theme(
  plot.title.position = "panel",
  panel.border = element_blank(),
  panel.grid.major.x = element_blank(),
  panel.grid.major.y = element_line(colour = "gray90", linewidth = 0.25),
  panel.grid.minor = element_blank(),
  axis.line = element_line(colour = "gray55", linewidth = 0.25),
  axis.text = element_text(size = 9 * manuscript_font_scale, colour = "gray25"),
  axis.title = element_text(size = 9 * manuscript_font_scale),
  legend.position = "none"
)

a_bottom <- a_bottom +
  labs(title = "e  Evapotranspiration", y = "Area fraction (%)") +
  gradient_theme
b_bottom <- b_bottom +
  labs(title = "f  Elevation", y = "Area fraction (%)") +
  gradient_theme
c_bottom <- c_bottom +
  labs(title = "g  Latitude", y = "Area fraction (%)") +
  gradient_theme

# Keep the joint-map key in the same order as the fingerprint columns.
joint_key_order <- c(
  "Both higher", "Both lower",
  "Magnitude higher \nDistribution lower",
  "Magnitude lower \nDistribution higher"
)

bar_joint <- bar_joint +
  scale_x_discrete(limits = rev(joint_key_order)) +
  scale_y_continuous(breaks = seq(0, 15, 5),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Area fraction (%)") +
  panel_theme +
  theme(
    panel.border = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text = element_text(size = 8 * manuscript_font_scale, colour = "gray25"),
    plot.title = element_text(size = 10 * manuscript_font_scale, face = "bold"),
    plot.caption = element_text(size = 8 * manuscript_font_scale, colour = "gray40", hjust = 0)
  )

# Figure assembly ----
common_legend <- get_legend(
  fig_a +
    theme(
      legend.position = "right",
      legend.title = element_blank(),
      legend.text = element_text(size = 9 * manuscript_font_scale),
      legend.key.height = unit(0.45, "cm"),
      legend.key.width = unit(0.35, "cm"),
      legend.margin = margin(0, 4, 0, 0)
    )
)

fig2_top <- ggarrange(
  fig_a, fig_b,
  nrow = 1, ncol = 2,
  common.legend = TRUE,
  legend.grob = common_legend,
  legend = "right"
)

fig2_joint <- ggarrange(
  fig_c,
  ggarrange(NULL, bar_joint, NULL,
            nrow = 3, heights = c(1, 1.25, 1)),
  ncol = 2, widths = c(4.3, 1)
)

# The joint-map key serves all four joint-agreement displays.
fig2_gradients <- ggarrange(
  a_bottom, b_bottom, c_bottom,
  nrow = 3, align = "v", legend = "none"
)

fig2_environments <- ggarrange(
  fig_fingerprints, fig2_gradients,
  ncol = 2, widths = c(1, 1.3), align = "h"
)

# Give the two individual-agreement maps a little more height.
fig2 <- ggarrange(
  fig2_top, fig2_joint, fig2_environments,
  nrow = 3, ncol = 1,
  heights = c(1.2, 1.9, 2.15)
)
save_manuscript_figure(fig2, file.path(paths$main, "fig2_agreement_environments"),
                       c(figure_widths, figure_height))
