# Figure 8 SI 01: global area fractions of product roles -----------------------
library(data.table)
library(ggplot2)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ---------------------------------------------------------------
paths <- manuscript_paths()
score_names <- c("score_mean_below_q25", "score_mean_central", "score_mean_above_q75",
  "score_match_below_average", "score_match_at_or_above_average")
category_labels <- c("Below Q25", "Q25-Q75", "Above Q75", "Below cell average", "At or above cell average")
category_colors <- setNames(c("#3B528B", "#B8D9A4", "#E6B450", "#BFCAD1", "#007C83"), category_labels)
product_labels <- c(bess = "BESS", camele = "CAMELE", `era5-land` = "ERA5-Land",
  synthesizedet = "SynthesizedET", fldas = "FLDAS", `gldas-clsm` = "GLDAS-CLSM",
  `gldas-noah` = "GLDAS-Noah", `gldas-vic` = "GLDAS-VIC", gleam = "GLEAM",
  jra55 = "JRA55", merra2 = "MERRA2", mod16a = "MOD16A", terraclimate = "TerraClimate")

# Two 100% stacked bars per product, preserving both complementary match roles.
fractions <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "global_product_role_area_fractions.rds")))
stopifnot(setequal(fractions$score, score_names), setequal(fractions$dataset, ANALYSIS_DATASETS),
  !anyDuplicated(fractions[, .(dataset, score)]))
product_order <- fractions[score == "score_mean_central"][order(rank, dataset), dataset]
fractions[, `:=`(category = factor(score, levels = score_names, labels = category_labels),
  product = factor(dataset, levels = rev(product_order)),
  family = factor(ifelse(score %in% score_names[1:3], "a  Mean ET", "b  Distribution match ratio"),
    levels = c("a  Mean ET", "b  Distribution match ratio")))]
partition_check <- fractions[, .(total = sum(area_fraction_pct)), .(dataset, family)]
stopifnot(all(is.finite(partition_check$total)), all(abs(partition_check$total - 100) < 1e-10))

fig_area_fractions <- ggplot(fractions, aes(area_fraction_pct, product, fill = category)) +
  geom_col(width = .72, orientation = "y", position = position_stack(reverse = TRUE),
    colour = "white", linewidth = .2) +
  facet_grid(. ~ family) +
  scale_fill_manual(values = category_colors, limits = category_labels, drop = FALSE,
    name = NULL, guide = guide_legend(nrow = 2, byrow = TRUE)) +
  scale_x_continuous(breaks = seq(0, 100, 25),
    expand = expansion(mult = c(0, .01))) +
  coord_cartesian(xlim = c(0, 100)) +
  scale_y_discrete(labels = product_labels, expand = expansion(add = .6)) +
  labs(x = "Area fraction (%)", y = NULL) +
  theme_bw(base_size = 11 * manuscript_font_scale) +
  theme(panel.border = element_blank(), panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(), panel.grid.major.x = element_line(colour = "gray90", linewidth = .3),
    axis.text = element_text(colour = "gray20", size = 10 * manuscript_font_scale),
    axis.ticks.y = element_blank(), strip.background = element_rect(fill = "gray96", colour = NA),
    strip.text = element_text(face = "bold", size = 11 * manuscript_font_scale),
    panel.spacing.x = grid::unit(10, "mm"), legend.position = "bottom",
    legend.key.width = grid::unit(7, "mm"), legend.key.height = grid::unit(5, "mm"),
    plot.margin = margin(12, 12, 10, 10))

save_manuscript_figure(fig_area_fractions,
  file.path(paths$si, "fig8_SI_01_product_role_area_fractions"), c(32, 23))
message("Saved SI product-role area fractions: two stacked bars per product.")
