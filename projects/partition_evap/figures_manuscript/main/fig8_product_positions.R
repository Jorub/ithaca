# Figure 8: global product positions and water-balance retention ranks --------
library(data.table)
library(ggplot2)
source("source/partition_evap_analysis.R")
source("source/partition_evap_graphics.R")
source("projects/partition_evap/figures_manuscript/source/manuscript_io.R", local = TRUE)

# Configuration ---------------------------------------------------------------
paths <- manuscript_paths()
score_names <- c("within_10pct_water_balance", "score_mean_below_q25", "score_mean_central",
  "score_mean_above_q75", "score_match_at_or_above_average")
category_labels <- c("Within 10%", "Below Q25", "Q25-Q75", "Above Q75", "At or above\ncell average")
product_labels <- c(bess = "BESS", camele = "CAMELE", `era5-land` = "ERA5-Land",
  synthesizedet = "SynthesizedET", fldas = "FLDAS", `gldas-clsm` = "GLDAS-CLSM",
  `gldas-noah` = "GLDAS-Noah", `gldas-vic` = "GLDAS-VIC", gleam = "GLEAM",
  jra55 = "JRA55", merra2 = "MERRA2", mod16a = "MOD16A", terraclimate = "TerraClimate")
sort_score <- "within_10pct_water_balance"
product_order <- sort(ANALYSIS_DATASETS)
family_names <- c("Water balance", "Mean ET", "Distribution match ratio")
rank_group_count <- ceiling(length(product_order) / 2)
rank_group_first <- 2 * seq_len(rank_group_count) - 1
rank_group_last <- pmin(rank_group_first + 1, length(product_order))
rank_group_labels <- ifelse(rank_group_first == rank_group_last,
  as.character(rank_group_first), paste0(rank_group_first, "-", rank_group_last))

# Sort by water-balance rank, with the highest basin frequency at top.
# Adjacent ranks share both size and viridis colour, giving one joint legend.
fractions <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "global_product_role_area_fractions.rds")))
water_balance_frequency <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP,
  "product_water_balance_frequency.rds")))
stopifnot(setequal(water_balance_frequency$dataset, product_order),
  !anyDuplicated(water_balance_frequency$dataset),
  all(is.finite(water_balance_frequency$basin_frequency_pct)))
# Water balance ranks use basin frequency, independently of grid-cell area fractions.
fractions <- rbindlist(list(fractions, water_balance_frequency[, .(dataset,
  score = "within_10pct_water_balance", rank, basin_frequency_pct,
  N_assessed_basins, N_within_10pct)]), use.names = TRUE, fill = TRUE)
stopifnot(all(score_names %in% fractions$score), setequal(fractions$dataset, product_order))
# The two match roles are complementary; display only at-or-above average.
fractions <- fractions[score %in% score_names]
product_order <- fractions[score == sort_score][order(rank, dataset), dataset]
stopifnot(nrow(fractions) == length(product_order) * length(score_names))
fractions[, rank_group := factor(ceiling(rank / 2),
  levels = seq_len(rank_group_count), labels = rank_group_labels)]
fractions[, `:=`(category = factor(score, levels = score_names, labels = category_labels),
  product = factor(dataset, levels = rev(product_order)),
  family = factor(fcase(startsWith(score, "score_mean_"), "Mean ET",
    score == "score_match_at_or_above_average", "Distribution match ratio",
    default = "Water balance"),
    levels = family_names))]
fig_roles <- ggplot(fractions, aes(category, product)) +
  geom_point(aes(size = rank_group, fill = rank_group), shape = 21,
    colour = "white", stroke = .4) +
  facet_grid(. ~ family, scales = "free_x", space = "free_x",
    labeller = as_labeller(c("Mean ET" = "Mean ET",
      "Distribution match ratio" = "Distribution\nmatch ratio",
      "Water balance" = "Water balance"))) +
  scale_size_manual(name = "Rank", limits = rank_group_labels, drop = FALSE,
    values = setNames(13 * sqrt(rev(seq_len(rank_group_count)) / rank_group_count), rank_group_labels)) +
  scale_fill_viridis_d(name = "Rank", option = "D", direction = 1,
    limits = rank_group_labels, drop = FALSE) +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE, title.position = "top", title.hjust = .5),
    size = guide_legend(nrow = 1, byrow = TRUE, title.position = "top", title.hjust = .5)) +
  scale_x_discrete(expand = expansion(add = c(.55, .7))) +
  scale_y_discrete(labels = product_labels, expand = expansion(add = .65)) +
  labs(x = NULL, y = NULL) +
  theme_bw(base_size = 11 * manuscript_font_scale) +
  theme(panel.border = element_blank(), panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "gray91", linewidth = .3),
    strip.background = element_rect(fill = "gray96", colour = NA),
    strip.text = element_text(face = "bold", size = 11 * manuscript_font_scale),
    axis.text = element_text(colour = "gray20", size = 10 * manuscript_font_scale),
    axis.ticks = element_blank(), panel.spacing.x = grid::unit(10, "mm"),
    legend.position = "bottom", legend.box = "horizontal",
    legend.spacing.x = grid::unit(5, "mm"), legend.box.margin = margin(t = 5),
    legend.key.height = grid::unit(14, "mm"), legend.key.width = grid::unit(14, "mm"),
    plot.margin = margin(12, 16, 10, 10))

# Export the prepared ranks; no scientific estimates are recalculated. --------
save_manuscript_figure(fig_roles,
  file.path(paths$main, "fig8_product_positions"), c(32, 28))
message("Saved main Figure 8: product positions and water-balance retention ranks.")
