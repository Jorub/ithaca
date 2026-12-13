# Figure 1: agreement metrics ----
library(data.table)
library(sf)
library(ggplot2)
library(ggpubr)

source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ----
paths <- manuscript_paths()
figure_size <- c(figure_widths, 25)

## data ----
agreement <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP, "dataset_agreement_grid_wise.rds"))
figure1_timeseries <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP, "figure1_timeseries.rds"))

# Prepared example statistics; locations and annual values are unchanged ------
methods <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "methods_example_statistics.rds"))
agreement_merge <- methods$agreement_merge
evap_data_a <- methods$evap_data_a
ks_annotation_low <- methods$ks_annotation_low
ks_annotation_high <- methods$ks_annotation_high
ks_panel <- methods$ks_panel
facet_annotation <- methods$facet_annotation
match_ratio <- methods$match_ratio

## panel a ----
panel_a <- ggplot(evap_data_a)+
  geom_point(aes(y = mean_evap_dataset, x = location_label,
                 col = rel_dataset_agreement),
             position = position_jitter(width = 0.02), alpha = 0.5)+
  geom_errorbar(data = agreement_merge,
                aes(ymin = ens_mean_q25, ymax = ens_mean_q75,
                    x = location_label),
                width = 0.1)+
  annotate(
    "text",
    x = "M2",
    y = 1450,
    label = "IQR == Q[75] - Q[25]",
    parse = TRUE,
    size = 3.5 * manuscript_font_scale
  )+
  geom_text(data = agreement_merge,
            aes(label = "IQR", color = rel_dataset_agreement,
                x = location_label,
                y = ens_mean_mean
            ), nudge_x = 0.15, size = 3.88 * manuscript_font_scale)+
  scale_color_manual(values = color_agreement)+
  labs(
    y = expression("Product mean ET" ~ "(" * mm ~ yr^{-1} * ")"),
    x = NULL,
    colour = NULL,
    title = "Same IQR, different agreement"
  ) +
  theme_fig1

## panel b ----

set.seed(42)
evap_mask_sample <- agreement[sample(.N, 50)]

panel_b <- ggplot(evap_mask_sample)+
  geom_point(aes(y = quant_range, x = ens_mean_mean),
             alpha = 0.2)+
  geom_point(data = agreement_merge,
             aes(y = quant_range, x = ens_mean_mean,
                 color = rel_dataset_agreement),
             size = 4.5, shape = 10)+
  geom_text(data = agreement_merge,
             aes(label = c("M1", "M2"), y = quant_range, x = ens_mean_mean,
                 color = rel_dataset_agreement),
             size = 3 * manuscript_font_scale, nudge_x = -120)+
  scale_color_manual(values = color_agreement)+
  labs(
    y = expression("Interquartile range" ~ "(" * mm ~ yr^{-1} * ")"),
    x = expression("Ensemble mean ET" ~ "(" * mm ~ yr^{-1} * ")"),
    colour = NULL,
    title = "IQR depends on mean ET"
  ) +
  theme_fig1

## panel c ----
panel_c <- ggplot(evap_mask_sample)+
  geom_point(aes(y = std_quant_range, x = ens_mean_mean),
             alpha = 0.2)+
  geom_point(data = agreement_merge,
             aes(y = std_quant_range, x = ens_mean_mean,
                 color = rel_dataset_agreement),
             size = 4.5, shape = 10)+
  geom_text(data = agreement_merge,
            aes(label = c("M1", "M2"), y = std_quant_range, x = ens_mean_mean,
                color = rel_dataset_agreement),
            size = 3 * manuscript_font_scale, nudge_x = -120)+
  geom_text(data = agreement_merge[rel_dataset_agreement == "Low"],
            aes(label = "high sIQR\nlow agreement", color = rel_dataset_agreement,
                x = ens_mean_mean+250,
                y = std_quant_range-0.08
            ), size = 3.88 * manuscript_font_scale)+
  geom_text(data = agreement_merge[rel_dataset_agreement == "High"],
            aes(label = "low sIQR\nhigh agreement", color = rel_dataset_agreement,
                x = ens_mean_mean-150,
                y = std_quant_range+0.14
            ), hjust = 1, size = 3.88 * manuscript_font_scale)+
  annotate(
    "text",
    x = 740,
    y = 0.48,
    label = "sIQR == frac(IQR, median(ET[plain(ensemble)]))",
    parse = TRUE,
    size = 3.5 * manuscript_font_scale
  )+
  scale_color_manual(values = color_agreement)+
  labs(
    y = expression("Standardized IQR" ~ "(-)"),
    x = expression("Ensemble mean ET" ~ "(" * mm ~ yr^{-1} * ")"),
    colour = NULL,
    title = "Standardized IQR"
  ) +
  theme_fig1

## panel d ----
thresholds_sIQR <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP,'thresholds_sIQR.RDS'))

evap_mask_sample[, rel_dataset_agreement := factor(rel_dataset_agreement,
                                                   levels = c("High","Above average",
                                                     "Average",
                                                     "Below average",
                                                     "Low")),]

agreement_merge[, rel_dataset_agreement := factor(rel_dataset_agreement,
                                                   levels = c("High","Above average",
                                                              "Average",
                                                              "Below average",
                                                              "Low")),]

agreement_bands_siqr <- data.frame(
  ymin = c(0.00, 0.10, 0.3, 0.7, 0.90),
  ymax = c(0.10, 0.3, 0.7, 0.90, 1.00),
  xmin = thresholds_sIQR[1:5],
  xmax = c(thresholds_sIQR[2:6]),
  agreement = factor(
    c("High", "Above average", "Average", "Below average", "Low"),
    levels = c("High", "Above average", "Average", "Below average", "Low")
  )
)

agreement_band_labels <- transform(
  agreement_bands_siqr,
  y = (ymin + ymax)/2,
  x = 1.50
)

panel_d <- ggplot(agreement)+
  geom_rect(
    data = agreement_bands_siqr,
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = agreement
    ),
    inherit.aes = FALSE,
    alpha = 0.6
  ) +
  stat_ecdf(aes(x = std_quant_range))+
  geom_text(
    data = agreement_band_labels,
    aes(x = x, y = y, label = agreement),
    inherit.aes = FALSE,
    hjust = 1,
    size = 3 * manuscript_font_scale, color = "gray25"
  ) +
  scale_fill_manual(values = color_agreement)+
  labs(
    x = expression("Standardized IQR" ~ "(-)"),
    y = expression("Empirical cumulative probability"),
    colour = NULL,
    title = "Agreement classes from sIQR"
  ) +
  geom_point(data = agreement_merge,
            aes(x = std_quant_range, y = c(0.09, 0.96)),
            size = 3, shape = 10)+
  geom_text(data = agreement_merge,
            aes(label = c("M1", "M2"), x = std_quant_range,
                y = c(0.05, 0.93)),
            size = 3 * manuscript_font_scale, nudge_x = c(0.1))+
  geom_hline(yintercept = c(0.1, 0.3, 0.7, 0.9), linewidth = 0.25,
             color = "gray35")+
  coord_cartesian(xlim = c(0, 1.55), expand = F)+
  theme_fig1

## ggarrange row 1 ----
fig1_row1 <- ggarrange(
  panel_a, panel_b, panel_c, panel_d,
  ncol = 4, nrow = 1,
  labels = c("a", "b", "c", "d"),
  font.label = list(size = 12 * manuscript_font_scale, face = "bold"),
  align = "hv",
  widths = c(1, 1, 1, 1)
)

# Distribution agreement -----


time_series_high <- figure1_timeseries[example_label == "D1"]
time_series_low <- figure1_timeseries[example_label == "D2"]

## panel e ----
label_e <- data.table(
  label = c("D1", "D2"),
  x = c(median(time_series_high$year), median(time_series_low$year)),
  y = c(
    mean(range(time_series_high$evap, na.rm = TRUE)),
    mean(range(time_series_low$evap, na.rm = TRUE))
  ),
  dist_dataset_agreement = c("High", "Low")
)

panel_e <- ggplot()+
  geom_line(data = time_series_high,
            aes(x = year, y = evap, group = dataset,
                color = dist_dataset_agreement))+
  geom_line(data = time_series_low,
            aes(x = year, y = evap, group = dataset,
                color = dist_dataset_agreement))+
  geom_label(
    data = label_e,
    aes(
      x = x,
      y = y,
      label = label,
      color = dist_dataset_agreement
    ),
    fill = "white",
    size = 3 * manuscript_font_scale
  ) +
  scale_color_manual(values = color_agreement)+
  labs(
    y = expression("Product annual ET" ~ "(" * mm ~ yr^{-1} * ")"),
    x = expression("Year"),
    colour = NULL,
    title = "Contrasting annual ET"
  ) +
  theme_fig1

## panel f ----

panel_f <- ggplot()+
  stat_ecdf(data = time_series_high[dataset %in% c("era5-land", "terraclimate")],
            aes(x = evap, group = dataset,
                color = "match"))+
  stat_ecdf(data = time_series_low[dataset %in% c("bess", "gldas-vic")],
            aes(x = evap, group = dataset,
                color = "no match"))+
  geom_segment(data = ks_annotation_low,
               aes(x = x,
                   y = y, yend = yend))+
  geom_text(
    data = ks_annotation_low,
    aes(
      x = x+10,
      y = label_y-0.3,
      label = sprintf("D = %.2f", D)
    ),
    inherit.aes = FALSE,
    hjust = -0.15,
    size = 3.3 * manuscript_font_scale
  ) +
  geom_text(
    data = ks_annotation_low,
    aes(
      x = x+10,
      y = label_y-0.2,
      label = "no match", color = "no match"
    ),
    inherit.aes = FALSE,
    hjust = -0.15,
    size = 3.3 * manuscript_font_scale
  ) +
  geom_segment(data = ks_annotation_high,
               aes(x = x, y = y, yend = yend))+
  geom_text(
    data = ks_annotation_high,
    aes(
      x = x-130,
      y = label_y+0.03,
      label = sprintf("D = %.2f", D)
    ),
    inherit.aes = FALSE,
    hjust = -0.15,
    size = 3.3 * manuscript_font_scale
  ) +
  geom_text(
    data = ks_annotation_high,
    aes(
      x = x-130,
      y = label_y+0.11,
      label = "match", color = "match"
    ),
    inherit.aes = FALSE,
    hjust = -0.15,
    size = 3.3 * manuscript_font_scale
  ) +
  scale_color_manual(values = match_cols)+
  labs(
    x = expression("Product annual ET" ~ "(" * mm ~ yr^{-1} * ")"),
    y = expression("Empirical cumulative probability"),
    colour = NULL,
    title = "Pairwise ECDF comparison"
  ) +
  theme_fig1

## panel g ----
facet_annotation[, label := sprintf(
  "%s\n%d / %d matches\n%.0f%%",
  location,
  n_matches,
  n_pairs,
  100 * match_ratio
)]

panel_g <- ggplot(ks_panel, aes(x = dataset.x, y = dataset.y, fill = match))+
  geom_tile(color = "white",lwd = 0.8,linetype = 1) +
  scale_fill_manual(values = c("No match" = "gray82","Match" = "gray20"))+
  labs(fill = "", x = "", y = "", title = "Pairwise match matrices")+
  theme_bw()+
  geom_label(
    data = facet_annotation,
    aes(
      x = Inf,
      y = -Inf,
      label = label
    ),
    inherit.aes = FALSE,
    hjust = 1.05,
    vjust = -0.1,
    size = 3 * manuscript_font_scale,
    label.size = 0.2,
    fill = "white"
  ) +
  facet_wrap(~location, nrow = 2)+
  theme_fig1+
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    strip.background = element_blank(),
    strip.text = element_blank()
  )

## panel h ----

thresholds_dist <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP,'thresholds_distribution_agreement.RDS'))
distribution <- agreement[, .(lon, lat, index = match_ratio)]


agreement_bands_dist <- data.frame(
  ymin = c(0.00, 0.10, 0.3, 0.7, 0.90),
  ymax = c(0.10, 0.3, 0.7, 0.90, 1.00),
  xmin = thresholds_dist[1:5],
  xmax = thresholds_dist[2:6],
  agreement = factor(
    c("Low", "Below average", "Average", "Above average", "High"),
    levels = c("Low", "Below average", "Average", "Above average", "High")
  )
)

agreement_band_labels_dist <- transform(
  agreement_bands_dist,
  y = (ymin + ymax) / 2,
  x = 0.97
)

panel_h <- ggplot(distribution) +
  geom_rect(
    data = agreement_bands_dist,
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = agreement
    ),
    inherit.aes = FALSE,
    alpha = 0.6
  ) +
  stat_ecdf(
    aes(x = index),
    linewidth = 0.5,
    colour = "black"
  ) +
  geom_hline(
    yintercept = c(0.10, 0.3, 0.7, 0.90),
    linewidth = 0.25,
    color = "gray35"
  ) +
  geom_text(
    data = agreement_band_labels_dist,
    aes(x = x, y = y, label = agreement),
    inherit.aes = FALSE,
    hjust = 1,
    size = 3 * manuscript_font_scale, color = "gray25"
  ) +
  geom_point(data = match_ratio,
             aes(x = match_ratio, y = c(0.98, 0.09)),
             size = 3, shape = 10)+
  geom_text(data = match_ratio,
            aes(label = c("D1", "D2"), x = match_ratio,
                y = c(0.94, 0.06)),
            size = 3 * manuscript_font_scale, nudge_x = c(0.06, 0.06))+
  scale_fill_manual(values = color_agreement, drop = FALSE) +
  coord_cartesian(xlim = c(0, 1))+
  labs(
    x = "Match ratio (-)",
    y = "Empirical cumulative probability",
    fill = NULL,
    title = "Agreement classes from match ratio"
  ) +
  theme_fig1 +
  theme(
    axis.text.x = element_text(
      angle = 25,
      hjust = 1,
      vjust = 1
    )
  )

## ggarrange row 2 ----

fig1_row2 <- ggarrange(
  panel_e, panel_f, panel_g, panel_h,
  ncol = 4, nrow = 1,
  labels = c("e","f", "g", "h"),
  font.label = list(size = 12 * manuscript_font_scale, face = "bold"),
  align = "hv",
  widths = c(1, 1, 1, 1)
)

# Patterns ----
example_locations_data <- data.table::copy(figure1_timeseries)

example_locations_data[dataset %in% EVAP_DATASETS_REANAL, dataset_type := "Reanalysis"]
example_locations_data[dataset %in% EVAP_DATASETS_REMOTE, dataset_type := "Remote"]
example_locations_data[dataset %in% EVAP_DATASETS_HYDROL, dataset_type := "Hydr./LSM model"]
example_locations_data[dataset %in% EVAP_DATASETS_ENSEMB, dataset_type := "Composite"]

example_locations_data[rel_dataset_agreement == "High",
                       rel_dataset_agreement := "High\nmagnitude\nagreement"]

example_locations_data[rel_dataset_agreement == "Low",
                       rel_dataset_agreement := "Low\nmagnitude\nagreement"]

example_locations_data[dist_dataset_agreement == "High",
                       dist_dataset_agreement := "High distribution\nagreement"]

example_locations_data[dist_dataset_agreement == "Low",
                       dist_dataset_agreement := "Low distribution\nagreement"]

example_locations_data[, ens_mean_mean := NULL]
example_locations_data <- merge(example_locations_data, methods$annual_means,
  by = c("lat", "lon", "dataset"), all.x = TRUE)

# Annotation labels for the 2 x 2 joint agreement examples
facet_labels <- data.table::data.table(
  rel_dataset_agreement = c(
    "High\nmagnitude\nagreement",
    "High\nmagnitude\nagreement",
    "Low\nmagnitude\nagreement",
    "Low\nmagnitude\nagreement"
  ),
  dist_dataset_agreement = c(
    "High distribution\nagreement",
    "Low distribution\nagreement",
    "High distribution\nagreement",
    "Low distribution\nagreement"
  ),
  example_label = c("D1", "M1", "M2", "D2"),
  example_desc = c(
    "High magnitude + high distribution",
    "High magnitude + low distribution",
    "Low magnitude + high distribution",
    "Low magnitude + low distribution"
  )
)

# Compute label positions within each facet
facet_label_pos <- example_locations_data[
  ,
  .(
    x = min(year, na.rm = TRUE) + 0.04 * diff(range(year, na.rm = TRUE)),
    y = max(evap, na.rm = TRUE) - 0.08 * diff(range(evap, na.rm = TRUE))
  ),
  by = .(rel_dataset_agreement, dist_dataset_agreement)
]

facet_labels <- merge(
  facet_labels,
  facet_label_pos,
  by = c("rel_dataset_agreement", "dist_dataset_agreement"),
  all.x = TRUE
)

facet_labels[, y := max(y), rel_dataset_agreement]

fig_types <- ggplot(example_locations_data)+
  geom_line(aes(y = evap,
                x = year, group = dataset), linewidth = 0.2)+
  geom_label(
    data = facet_labels,
    aes(
      x = x,
      y = y,
      label = example_label
    ),
    inherit.aes = FALSE,
    label.size = 0.25,
    size = 3.5 * manuscript_font_scale,
    fontface = "bold",
    fill = "white"
  ) +
  facet_grid(rel_dataset_agreement~dist_dataset_agreement, scales = 'free')+
  labs(y = expression(paste('Product annual ET (mm yr'^-1,')')), x = 'Year')+
  theme_fig1+
  theme(strip.background = element_blank(),
        strip.text = element_text(size = 10 * manuscript_font_scale, face = "plain"),
        panel.spacing = unit(0.6, "lines"),
        panel.background = element_rect(fill = "white", color = NA),
        panel.border = element_rect(color = "black", fill = NA, linewidth = 0.4))

# ggarrange ----
row1 <- annotate_figure(
  fig1_row1, top = text_grob("Magnitude agreement", face = "bold",
                             size = 13 * manuscript_font_scale)
)

row2 <- annotate_figure(
  fig1_row2, top = text_grob("Distribution agreement", face = "bold",
                             size = 13 * manuscript_font_scale)
)

agreement_pattern <- annotate_figure(fig_types,
                              top = text_grob("Joint agreement patterns",
                              face = "bold", size = 13 * manuscript_font_scale))

figure_1 <- ggarrange(row1, row2, agreement_pattern,
                      labels = c("", "", "i"),
                      nrow = 3, align = "hv", font.label = list(size = 14 * manuscript_font_scale, face = "bold"))

save_manuscript_figure(figure_1, file.path(paths$main, "fig1_methods"), figure_size)
