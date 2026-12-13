# Global agreement summaries and methods examples ----
library(data.table)
source("source/partition_evap_analysis.R")

source("source/partition_evap_statistics.R", local = TRUE)

# Configuration ----
fingerprint_min_cells <- 1000L

# Data ----
dataset_agreement_grid_wise <- readRDS(paste0(
  PATH_SAVE_PARTITION_EVAP, "dataset_agreement_grid_wise.rds"
))
stopifnot(!anyDuplicated(dataset_agreement_grid_wise[, .(lon, lat)]))

agreement_levels <- c(
  "Low",
  "Below average",
  "Average",
  "Above average",
  "High"
)

dataset_agreement_grid_wise[, rel_dataset_agreement := factor(
  rel_dataset_agreement,
  levels = agreement_levels,
  ordered = TRUE
)]

dataset_agreement_grid_wise[, dist_dataset_agreement := factor(
  dist_dataset_agreement,
  levels = agreement_levels,
  ordered = TRUE
)]

dataset_agreement_grid_wise[, joint_agreement := NA_character_]

dataset_agreement_grid_wise[rel_dataset_agreement %in% c("High", "Above average") &
                              dist_dataset_agreement %in% c("High", "Above average"),
                            joint_agreement:= "Both higher"]
dataset_agreement_grid_wise[rel_dataset_agreement %in% c("Low", "Below average") &
                              dist_dataset_agreement %in% c("Low", "Below average"),
                            joint_agreement:= "Both lower"]
dataset_agreement_grid_wise[rel_dataset_agreement %in% c("High", "Above average") &
                              dist_dataset_agreement %in% c("Low", "Below average"),
                            joint_agreement:= "Magnitude higher \nDistribution lower"]
dataset_agreement_grid_wise[rel_dataset_agreement %in% c("Low", "Below average") &
                              dist_dataset_agreement %in% c("High", "Above average"),
                            joint_agreement:= "Magnitude lower \nDistribution higher"]

dataset_agreement_grid_wise[is.na(joint_agreement), joint_agreement := "Average"]

dataset_agreement_grid_wise[, joint_agreement:= as.factor(joint_agreement)]


total_area <- dataset_agreement_grid_wise[,
                                          sum(area, na.rm = TRUE)
]

joint_area_stats <- dataset_agreement_grid_wise[,.(
  area_fraction = sum(area, na.rm = TRUE) / total_area
), by = joint_agreement]

joint_land <- dataset_agreement_grid_wise[, .(area_agreement = sum(area), N_cells = .N), .(land_cover_short_class, rel_dataset_agreement, dist_dataset_agreement)]
joint_land[, environment := land_cover_short_class]
joint_land[, group := "Landcover"]
joint_land[, land_cover_short_class := NULL]
joint_land <- joint_land[complete.cases(joint_land)]

joint_biome <- dataset_agreement_grid_wise[, .(area_agreement = sum(area), N_cells = .N), .(biome_short_class, rel_dataset_agreement, dist_dataset_agreement)]
joint_biome[, environment := biome_short_class]
joint_biome[, group := "Biome"]
joint_biome[, biome_short_class := NULL]
joint_biome <- joint_biome[complete.cases(joint_biome)]

joint_KG <- dataset_agreement_grid_wise[, .(area_agreement = sum(area), N_cells = .N), .(KG_beck_v2, rel_dataset_agreement, dist_dataset_agreement)]
joint_KG[, environment := KG_beck_v2]
joint_KG[, group := "Koeppen Geiger"]
joint_KG[, KG_beck_v2 := NULL]
joint_KG <- joint_KG[complete.cases(joint_KG)]

joint_IPCC <- dataset_agreement_grid_wise[, .(area_agreement = sum(area), N_cells = .N), .(IPCC_ref_region, rel_dataset_agreement, dist_dataset_agreement)]
joint_IPCC[, environment := IPCC_ref_region]
joint_IPCC[, group := "IPCC regions"]
joint_IPCC[, IPCC_ref_region := NULL]
joint_IPCC <- joint_IPCC[complete.cases(joint_IPCC)]

joint_evap_agreement <- merge(joint_land, joint_biome, all = T,
                              by = c("group", "environment",
                                     "area_agreement", "N_cells",
                                     "rel_dataset_agreement",
                                     "dist_dataset_agreement"))

joint_evap_agreement <- merge(joint_evap_agreement, joint_KG, all = T,
                              by = c("group", "environment",
                                     "area_agreement", "N_cells",
                                     "rel_dataset_agreement",
                                     "dist_dataset_agreement"))

joint_evap_agreement <- merge(joint_evap_agreement, joint_IPCC, all = T,
                              by = c("group", "environment",
                                     "area_agreement", "N_cells",
                                     "rel_dataset_agreement",
                                     "dist_dataset_agreement"))

joint_evap_agreement[, area_fraction := area_agreement/sum(area_agreement), .(environment, group)]

lower <- c("Low", "Below average")
higher <- c("High", "Above average")

# Select the strongest class within each mask for each joint agreement category.
fingerprint_classes <- copy(joint_evap_agreement)
fingerprint_classes[, assessed_cells := sum(N_cells), .(group, environment)]
fingerprint_classes[, category := fcase(
  rel_dataset_agreement %in% higher & dist_dataset_agreement %in% higher, "Both higher",
  rel_dataset_agreement %in% lower & dist_dataset_agreement %in% lower, "Both lower",
  rel_dataset_agreement %in% higher & dist_dataset_agreement %in% lower, "Magnitude higher",
  rel_dataset_agreement %in% lower & dist_dataset_agreement %in% higher, "Distribution higher",
  default = NA_character_
)]
fingerprint_classes <- fingerprint_classes[!is.na(category) & assessed_cells >= fingerprint_min_cells, .(
  area_fraction = sum(area_fraction), area = sum(area_agreement), N_cells = first(assessed_cells)
), .(group, environment, category)]
# Break exact ties by larger assessed area, then class order.
setorder(fingerprint_classes, group, category, -area_fraction, -area, environment)
fingerprint_selection <- fingerprint_classes[, .SD[1L], .(group, category)]
environments <- unique(fingerprint_selection$environment)

group_names <- unique(joint_evap_agreement$group)

all_order <- make_environment_order(
  joint_evap_agreement,
  group_name = group_names
)

environments_order <- as.character(all_order[all_order %in% environments])

environments <- rev(environments_order)

environments_select <- joint_evap_agreement[environment %in% environments]

environments_select[, environment := factor(environment, levels = environments,
                                            ordered = T)]

environments_select_higher <- environments_select[rel_dataset_agreement %in% higher &
                                                    dist_dataset_agreement %in%  higher,
                                                  .(x = "Both higher", area_fraction = sum(area_fraction)), .(environment)]
environments_select_higher <- merge(environments_select_higher,
                                    environments_select[,.(environment = unique(environment))],
                                    all = T, by = "environment")
environments_select_higher[is.na(area_fraction), area_fraction := 0]
environments_select_higher[is.na(x), x := "Both higher"]
environments_select_higher[, x_pos := 1]

environments_select_lower <- environments_select[rel_dataset_agreement %in% lower &
                                                   dist_dataset_agreement %in%  lower,
                                                 .(x = "Both lower", area_fraction = sum(area_fraction)), .(environment)]
environments_select_lower <- merge(environments_select_lower,
                                   environments_select[,.(environment = unique(environment))],
                                   all = T, by = "environment")
environments_select_lower[is.na(area_fraction), area_fraction := 0]
environments_select_lower[is.na(x), x := "Both lower"]
environments_select_lower[, x_pos := 2]

environments_select_q_higher <- environments_select[rel_dataset_agreement %in% higher &
                                                      dist_dataset_agreement %in% lower,
                                                    .(x = "Magnitude \nhigher", area_fraction = sum(area_fraction)), .(environment)]
environments_select_q_higher <- merge(environments_select_q_higher,
                                      environments_select[,.(environment = unique(environment))],
                                      all = T, by = "environment")
environments_select_q_higher[is.na(area_fraction), area_fraction := 0]
environments_select_q_higher[is.na(x), x := "Magnitude \nhigher"]
environments_select_q_higher[, x_pos := 3]

environments_select_d_higher <- environments_select[rel_dataset_agreement %in% lower &
                                                      dist_dataset_agreement %in% higher,
                                                    .(x = "Distribution \nhigher", area_fraction = sum(area_fraction)), .(environment)]
environments_select_d_higher <- merge(environments_select_d_higher,
                                      environments_select[,.(environment = unique(environment))],
                                      all = T, by = "environment")
environments_select_d_higher[is.na(area_fraction), area_fraction := 0]
environments_select_d_higher[is.na(x), x := "Distribution \nhigher"]
environments_select_d_higher[, x_pos := 4]

dataset_agreement_grid_wise[, lat_classes := cut(lat, seq(-60, 90, 30))]

## labels ----
evap_quant_labels <- levels(dataset_agreement_grid_wise$evap_quant)
elev_labels <- levels(dataset_agreement_grid_wise$elev_class)
lat_labels <- levels(dataset_agreement_grid_wise$lat_classes)

## summarize evap quantiles ----
dataset_agreement_grid_wise[evap_quant %in% evap_quant_labels[c(1,2)], evap_quant_v2 := "0-0.2"]
dataset_agreement_grid_wise[evap_quant %in% evap_quant_labels[c(3,4)], evap_quant_v2 := "0.2-0.4"]
dataset_agreement_grid_wise[evap_quant %in% evap_quant_labels[c(5,6)], evap_quant_v2 := "0.4-0.6"]
dataset_agreement_grid_wise[evap_quant %in% evap_quant_labels[c(7,8)], evap_quant_v2 := "0.6-0.8"]
dataset_agreement_grid_wise[evap_quant %in% evap_quant_labels[c(9,10)], evap_quant_v2 := "0.8-1"]
dataset_agreement_grid_wise[, evap_quant_v2 := as.factor(evap_quant_v2)]

joint_evap_agreement <- dataset_agreement_grid_wise[, .(area_agreement = sum(area)), .(evap_quant_v2, rel_dataset_agreement, dist_dataset_agreement)]
joint_evap_agreement[rel_dataset_agreement %in% c("Low", "Below average")
                     & dist_dataset_agreement %in% c("Low", "Below average"),
                     joint_agreement := "Both lower",]

joint_evap_agreement[rel_dataset_agreement %in% c("High", "Above average")
                     & dist_dataset_agreement %in% c("High", "Above average"),
                     joint_agreement := "Both higher",]

joint_evap_agreement[rel_dataset_agreement %in% c("High", "Above average")
                     & dist_dataset_agreement %in% c("Low", "Below average"),
                     joint_agreement := "Magnitude higher",]

joint_evap_agreement[rel_dataset_agreement %in% c("Low", "Below average")
                     & dist_dataset_agreement %in% c("High", "Above average"),
                     joint_agreement := "Distribution higher",]

joint_evap_agreement[, sum_area_agreement := sum(area_agreement), .(evap_quant_v2, joint_agreement)]
joint_evap_agreement[, area_fraction := sum_area_agreement/sum(area_agreement), .(evap_quant_v2)]

joint_agreement <- unique(joint_evap_agreement[,.(evap_quant_v2, area_fraction, joint_agreement)])
joint_agreement <- joint_agreement[complete.cases(joint_agreement)]

et_gradient <- copy(joint_agreement)

joint_evap_agreement <- dataset_agreement_grid_wise[, .(area_agreement = sum(area)), .(elev_class, rel_dataset_agreement, dist_dataset_agreement)]
joint_evap_agreement[rel_dataset_agreement %in% c("Low", "Below average")
                     & dist_dataset_agreement %in% c("Low", "Below average"),
                     joint_agreement := "Both lower",]

joint_evap_agreement[rel_dataset_agreement %in% c("High", "Above average")
                     & dist_dataset_agreement %in% c("High", "Above average"),
                     joint_agreement := "Both higher",]

joint_evap_agreement[rel_dataset_agreement %in% c("High", "Above average")
                     & dist_dataset_agreement %in% c("Low", "Below average"),
                     joint_agreement := "Magnitude higher",]

joint_evap_agreement[rel_dataset_agreement %in% c("Low", "Below average")
                     & dist_dataset_agreement %in% c("High", "Above average"),
                     joint_agreement := "Distribution higher",]

joint_evap_agreement[, sum_area_agreement := sum(area_agreement), .(elev_class, joint_agreement)]
joint_evap_agreement[, area_fraction := sum_area_agreement/sum(area_agreement), .(elev_class)]

joint_agreement <- unique(joint_evap_agreement[,.(elev_class, area_fraction, joint_agreement)])
joint_agreement <- joint_agreement[complete.cases(joint_agreement)]

elevation_gradient <- copy(joint_agreement)

joint_evap_agreement <- dataset_agreement_grid_wise[, .(area_agreement = sum(area)), .(lat_classes, rel_dataset_agreement, dist_dataset_agreement)]
joint_evap_agreement[rel_dataset_agreement %in% c("Low", "Below average")
                     & dist_dataset_agreement %in% c("Low", "Below average"),
                     joint_agreement := "Both lower",]

joint_evap_agreement[rel_dataset_agreement %in% c("High", "Above average")
                     & dist_dataset_agreement %in% c("High", "Above average"),
                     joint_agreement := "Both higher",]

joint_evap_agreement[rel_dataset_agreement %in% c("High", "Above average")
                     & dist_dataset_agreement %in% c("Low", "Below average"),
                     joint_agreement := "Magnitude higher",]

joint_evap_agreement[rel_dataset_agreement %in% c("Low", "Below average")
                     & dist_dataset_agreement %in% c("High", "Above average"),
                     joint_agreement := "Distribution higher",]
joint_evap_agreement[, sum_area_agreement := sum(area_agreement), .(lat_classes, joint_agreement)]
joint_evap_agreement[, area_fraction := sum_area_agreement/sum(area_agreement), .(lat_classes)]

joint_agreement <- unique(joint_evap_agreement[,.(lat_classes, area_fraction, joint_agreement)])
joint_agreement <- joint_agreement[complete.cases(joint_agreement)]

latitude_gradient <- copy(joint_agreement)
saveRDS(list(joint_map_class = dataset_agreement_grid_wise$joint_agreement,
  joint_area_stats = joint_area_stats, fingerprints = list(environments_select_higher,
    environments_select_lower, environments_select_q_higher, environments_select_d_higher),
  fingerprint_selection = fingerprint_selection, fingerprint_min_cells = fingerprint_min_cells,
  et_gradient = et_gradient, elevation_gradient = elevation_gradient, latitude_gradient = latitude_gradient,
  elevation_labels = elev_labels, latitude_labels = lat_labels), file.path(PATH_SAVE_PARTITION_EVAP, "global_agreement_summaries.rds"))

# Continuous agreement summaries ---------------------------------------------
continuous <- list(quantiles = lapply(dataset_agreement_grid_wise[, .(ens_mean_mean, quant_range, std_quant_range, match_ratio)],
  quantile, probs = c(.05, .50, .95), na.rm = TRUE))
model <- lm(quant_range ~ ens_mean_mean + 0, data = dataset_agreement_grid_wise)
continuous$iqr_mean_model <- list(slope = coef(model), r_squared = summary(model)$r.squared)
saveRDS(continuous, file.path(PATH_SAVE_PARTITION_EVAP, "continuous_agreement_summaries.rds"))

# Selected methods examples ---------------------------------------------------
figure1_timeseries <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "figure1_timeseries.rds"))
selected_locations <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "figure1_selected_locations.rds"))
# Magnitude agreement -----
agreement_high <- selected_locations[example_label == "M1"]
agreement_low <- selected_locations[example_label == "M2"]

agreement_merge <- data.table::rbindlist(
  list(agreement_high, agreement_low),
  use.names = TRUE,
  fill = TRUE
)

agreement_merge <- subset(agreement_merge, select = c("lon", "lat",
                                                      "rel_dataset_agreement",
                                                      "std_quant_range", "ens_mean_q25",
                                                      "ens_mean_mean", "ens_mean_q75",
                                                      "quant_range"))

# Recover the ensemble median from the example products' temporal means.
magnitude_product_means <- figure1_timeseries[
  example_label %in% c("M1", "M2"),
  .(evap_mean = mean(evap)), .(lon, lat, dataset)
]
magnitude_medians <- magnitude_product_means[, .(
  ens_mean_median = median(evap_mean)
), .(lon, lat)]
agreement_merge <- merge(agreement_merge, magnitude_medians,
                          by = c("lon", "lat"), all.x = TRUE)

evap_time_high <- figure1_timeseries[example_label == "M1"]
evap_time_high[, mean_evap_dataset := mean(evap), .(dataset)]
evap_time_high_sub <- subset(evap_time_high, select = c("lon", "lat", "mean_evap_dataset",
                                                      "rel_dataset_agreement",
                                                      "std_quant_range", "ens_mean_q25",
                                                      "ens_mean_mean", "ens_mean_q75",
                                                      "quant_range"))

evap_time_low <- figure1_timeseries[example_label == "M2"]
evap_time_low[, mean_evap_dataset := mean(evap), .(dataset)]
evap_time_low_sub <- subset(evap_time_low, select = c("lon", "lat", "mean_evap_dataset",
                                                        "rel_dataset_agreement",
                                                        "std_quant_range", "ens_mean_q25",
                                                        "ens_mean_mean", "ens_mean_q75",
                                                        "quant_range"))

evap_data_a <- merge(evap_time_high_sub, evap_time_low_sub, all = T,
                     by = c("lon", "lat", "mean_evap_dataset",
                            "rel_dataset_agreement",
                            "std_quant_range", "ens_mean_q25",
                            "ens_mean_mean", "ens_mean_q75",
                            "quant_range"))
evap_data_a <- unique(evap_data_a)


evap_data_a[rel_dataset_agreement == "High", location_label := "M1"]
evap_data_a[rel_dataset_agreement == "Low", location_label := "M2"]
agreement_merge[rel_dataset_agreement == "High", location_label := "M1"]
agreement_merge[rel_dataset_agreement == "Low", location_label := "M2"]


time_series_high <- figure1_timeseries[example_label == "D1"]
time_series_low <- figure1_timeseries[example_label == "D2"]
ks_test_gridwise <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "ks_test_gridwise.rds"))
x1 <- time_series_low[dataset %in% c("bess"), evap]
x2 <- time_series_low[dataset %in% c("gldas-vic"), evap]

# KS test
p_value <- ks_test_gridwise[lon == time_series_low$lon[1] & lat == time_series_low$lat[1] &
  ((dataset.x == "bess" & dataset.y == "gldas-vic") |
   (dataset.y == "bess" & dataset.x == "gldas-vic")), KS_test_p]

# ECDF functions
f1 <- ecdf(x1)
f2 <- ecdf(x2)

# Evaluate both ECDFs at all observed ET values
x_all <- sort(unique(c(x1, x2)))

d_all <- abs(f1(x_all) - f2(x_all))

# x-position of maximum vertical distance
x_D <- x_all[which.max(d_all)]

# ECDF values at that point
y1_D <- f1(x_D)
y2_D <- f2(x_D)

D_value <- max(d_all)

ks_annotation_low <- data.table(
  x = x_D,
  y = min(y1_D, y2_D),
  yend = max(y1_D, y2_D),
  label_y = mean(c(y1_D, y2_D)),
  D = D_value,
  p_value = p_value
)

x1 <- time_series_high[dataset %in% c("era5-land"), evap]
x2 <- time_series_high[dataset %in% c("terraclimate"), evap]

# KS test
p_value <- ks_test_gridwise[lon == time_series_high$lon[1] & lat == time_series_high$lat[1] &
  ((dataset.x == "era5-land" & dataset.y == "terraclimate") |
   (dataset.y == "era5-land" & dataset.x == "terraclimate")), KS_test_p]

# ECDF functions
f1 <- ecdf(x1)
f2 <- ecdf(x2)

# Evaluate both ECDFs at all observed ET values
x_all <- sort(unique(c(x1, x2)))

d_all <- abs(f1(x_all) - f2(x_all))

# x-position of maximum vertical distance
x_D <- x_all[which.max(d_all)]

# ECDF values at that point
y1_D <- f1(x_D)
y2_D <- f2(x_D)

D_value <- max(d_all)

ks_annotation_high <- data.table(
  x = x_D,
  y = min(y1_D, y2_D),
  yend = max(y1_D, y2_D),
  label_y = mean(c(y1_D, y2_D)),
  D = D_value,
  p_value = p_value
)

agreement_select_high <- selected_locations[example_label == "D1"]
agreement_select_low <- selected_locations[example_label == "D2"]
ks_high <- merge(agreement_select_high, ks_test_gridwise, by = c("lon", "lat") )
ks_low <- merge(agreement_select_low, ks_test_gridwise, by = c("lon", "lat") )

ks_panel <- rbind(ks_high, ks_low)
ks_panel[, matching := KS_test_p > 0.05]
ks_panel[matching == T, match := "Match"]
ks_panel[matching == F, match := "No match"]
ks_panel[dist_dataset_agreement == "High", location := "D1"]
ks_panel[dist_dataset_agreement == "Low", location := "D2"]

facet_annotation <- ks_panel[
  ,
  .(
    n_matches = sum(matching),
    n_pairs = .N,
    match_ratio = mean(matching)
  ),
  by = location
]

match_ratio <- ks_panel[, .(match_ratio = mean(matching %in% TRUE)), dist_dataset_agreement]
annual_means <- copy(figure1_timeseries)
annual_means[, evap_mean := mean(evap), .(lat, lon, dataset)]
annual_means[, ens_mean_mean := mean(evap_mean), .(lat, lon)]
annual_means <- unique(annual_means[, .(lat, lon, dataset, evap_mean, ens_mean_mean)])
saveRDS(list(annual_means = annual_means, agreement_merge = agreement_merge, evap_data_a = evap_data_a, ks_panel = ks_panel,
  ks_annotation_low = ks_annotation_low, ks_annotation_high = ks_annotation_high,
  facet_annotation = facet_annotation, match_ratio = match_ratio), file.path(PATH_SAVE_PARTITION_EVAP, "methods_example_statistics.rds"))

# Centered versus uncentered distribution comparison --------------------------
centered <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "anomaly_distribution_agreement_index_gridwise.rds"))
uncentered <- readRDS(file.path(PATH_SAVE_PARTITION_EVAP, "distribution_agreement_index_gridwise.rds"))
centering <- merge(centered, uncentered, by = c("lat", "lon"))
centering[, index_diff := index.x - index.y]
saveRDS(centering, file.path(PATH_SAVE_PARTITION_EVAP, "centering_comparison.rds"))
