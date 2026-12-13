# Basin environmental composition on the assessed agreement grid --------------
library(data.table)
source("source/partition_evap_analysis.R")

# Configuration ---------------------------------------------------------------
basin_group_file <- Sys.getenv("ITHACA_BASIN_GROUPS", unset = file.path(
  "projects", "partition_evap", "figures_manuscript", "basin_environment_groups.csv"))
output_folder <- file.path(PATH_SAVE_PARTITION_EVAP, "basin_environments")
environment_columns <- c("Land cover" = "land_cover_short_class", "Biome" = "biome_short_class",
  "Climate (Beck v2)" = "KG_beck_v2", "Elevation" = "elev_class", "ET quantile" = "et_quantile_group")
unknown_label <- "Unclassified"
climate_codes <- c("Af", "Am", "Aw", "BWh", "BWk", "BSh", "BSk", "Csa", "Csb", "Csc",
  "Cwa", "Cwb", "Cwc", "Cfa", "Cfb", "Cfc", "Dsa", "Dsb", "Dsc", "Dsd", "Dwa", "Dwb",
  "Dwc", "Dwd", "Dfa", "Dfb", "Dfc", "Dfd", "ET", "EF", unknown_label)

# Inputs ---------------------------------------------------------------------
basins <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "retained_pair_consistency_summary.rds")))
criteria <- attr(basins, "criteria")
pairs <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "retained_pair_consistency_pairs.rds")))
grid <- as.data.table(readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "dataset_agreement_grid_wise.rds")))
masks <- as.data.table(readRDS(file.path(PATH_SAVE, "misc", "masks_global_IPCC.rds")))[
  , .(lon, lat, KG_beck_v2 = as.character(KG_beck_v2))]
groups <- fread(basin_group_file, colClasses = c(ma_basin = "character"))
basins[, ma_basin := as.character(ma_basin)]
grid[, ma_basin := as.character(ma_basin)]
stopifnot(!anyDuplicated(groups$ma_basin), setequal(groups$ma_basin, basins$ma_basin),
  !anyDuplicated(grid[, .(lon, lat)]), !anyDuplicated(masks[, .(lon, lat)]))
name_check <- merge(basins[, .(ma_basin, basin_name)],
  groups[, .(ma_basin, group_basin_name = basin_name)], by = "ma_basin")
stopifnot(all(name_check$basin_name == name_check$group_basin_name))

# Preserve the existing global ET deciles, combined into quintiles ------------
et_deciles <- levels(grid$evap_quant)
et_groups <- c("0-0.2", "0.2-0.4", "0.4-0.6", "0.6-0.8", "0.8-1")
stopifnot(length(et_deciles) == 2 * length(et_groups))
grid[, et_quantile_group := factor(et_groups[ceiling(
  match(as.character(evap_quant), et_deciles) / 2)], levels = et_groups, ordered = TRUE)]
grid <- grid[ma_basin %in% basins$ma_basin & is.finite(area) & area > 0]
if ("KG_beck_v2" %in% names(grid)) grid[, KG_beck_v2 := NULL]
N_grid <- nrow(grid)
grid <- merge(grid, masks, by = c("lon", "lat"), all.x = TRUE, sort = FALSE)
stopifnot(nrow(grid) == N_grid, setequal(grid$ma_basin, basins$ma_basin))

# Area fractions share the same assessed-area denominator across all masks ----
basin_area <- grid[, .(assessed_area_m2 = sum(area), N_grid_cells = .N), ma_basin]
class_levels <- list()
area_parts <- list()
for (environment in names(environment_columns)) {
  column <- environment_columns[[environment]]
  classes <- levels(grid[[column]])
  if (is.null(classes)) classes <- sort(unique(as.character(grid[[column]])))
  classes <- classes[!is.na(classes)]
  mask <- grid[, .(ma_basin, area_m2 = area, environmental_class = as.character(get(column)))]
  mask[is.na(environmental_class) | !nzchar(environmental_class), environmental_class := unknown_label]
  if (environment == "Climate (Beck v2)") {
    stopifnot(all(mask$environmental_class %in% climate_codes))
    classes <- climate_codes[climate_codes %in% unique(mask$environmental_class)]
  } else if (any(mask$environmental_class == unknown_label)) {
    classes <- unique(c(classes, unknown_label))
  }
  class_levels[[environment]] <- classes
  area <- mask[, .(area_m2 = sum(area_m2)), .(ma_basin, environmental_class)]
  area <- merge(CJ(ma_basin = basins$ma_basin, environmental_class = classes), area,
    by = c("ma_basin", "environmental_class"), all.x = TRUE)
  area[is.na(area_m2), area_m2 := 0]
  area <- merge(area, basin_area, by = "ma_basin", all.x = TRUE)
  area[, `:=`(environmental_category = environment, area_fraction = area_m2 / assessed_area_m2)]
  area_parts[[environment]] <- area
}
fractions <- rbindlist(area_parts)
checks <- fractions[, .(total = sum(area_fraction)), .(ma_basin, environmental_category)]
stopifnot(all(abs(checks$total - 1) < 1e-10), !anyDuplicated(fractions[
  , .(ma_basin, environmental_category, environmental_class)]))

# Manual memberships are preserved; outcome-based display order is explicit ---
basins <- merge(basins, groups[, .(ma_basin, group_code, discussion_group, group_order)],
  by = "ma_basin", all.x = TRUE)
basins[, consistency := proportion_joint]
basin_order <- basins[order(group_order, !is.finite(consistency), -consistency,
  -N_retained, -proportion_gap, as.integer(ma_basin), na.last = TRUE), ma_basin]
basins[, `:=`(grouped_rank = match(ma_basin, basin_order),
  basin_plot = factor(ma_basin, levels = basin_order))]
setorder(basins, grouped_rank)
group_sizes <- basins[, .(N_basins = .N), .(group_order, group_code, discussion_group)]
setorder(group_sizes, group_order)
fractions <- merge(fractions, basins[, .(ma_basin, basin_name, group_code, discussion_group,
  group_order, grouped_rank, N_retained, N_assessable_pairs, proportion_joint,
  proportion_gap, proportion_area_20)], by = "ma_basin", all.x = TRUE)
fractions[, basin_plot := factor(ma_basin, levels = basin_order)]
setorder(fractions, grouped_rank, environmental_category, environmental_class)

# Per-pair medians for the unchanged preliminary tree outcome definitions -----
pair_metric_parts <- list()
for (metric in c("compensation", "gap_pp", "large_difference_fraction")) {
  multiplier <- if (metric == "gap_pp") 1 else 100
  values <- pairs[, {
    valid <- get(metric)[is.finite(get(metric))] * multiplier
    .(N_valid = length(valid), median = if (length(valid)) median(valid) else NA_real_)
  }, ma_basin]
  values[, `:=`(metric = metric, population = "Retained products")]
  pair_metric_parts[[metric]] <- values
}
pair_metrics <- rbindlist(pair_metric_parts)

# Export canonical analysis inputs for figures and preliminary models ---------
dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
attr(basins, "criteria") <- criteria
saveRDS(list(basin_summary = basins, environmental_fractions = fractions,
  memberships = groups, group_sizes = group_sizes, class_levels = class_levels,
  climate_detail = "full", pair_metric_summaries = pair_metrics,
  sources = list(land_cover = "MODIS", biome = "Dinerstein", climate = "Beck v2, 1991-2020",
    elevation = "ETOPO", ET = "2000-2019 global ensemble-mean quintiles")),
  file.path(PATH_SAVE_PARTITION_EVAP, "basin_environmental_composition.rds"))
fwrite(basins, file.path(output_folder, "basin_environmental_summary.csv"))
fwrite(fractions[environmental_category != "Climate (Beck v2)"],
  file.path(output_folder, "basin_environmental_area_fractions.csv"))
fwrite(fractions[environmental_category == "Climate (Beck v2)", .(
  ma_basin, KG_beck_v2 = environmental_class, area_m2, assessed_area_m2, N_grid_cells, area_fraction)],
  file.path(output_folder, "basin_beck_v2_class_fractions.csv"))
fwrite(pair_metrics, file.path(output_folder, "basin_pair_metric_summaries.csv"))
message("Recalculated five environmental compositions for ", nrow(basins), " basins.")
