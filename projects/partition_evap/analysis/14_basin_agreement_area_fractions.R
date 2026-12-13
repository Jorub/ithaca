# Agreement over water basins defined in Ma et al. 2023
source('source/partition_evap_analysis.R')

dataset_agreement_grid_wise <- readRDS(paste0(PATH_SAVE_PARTITION_EVAP, "dataset_agreement_grid_wise.rds"))


ma_grid_data <- dataset_agreement_grid_wise[!is.na(ma_basin)]
saveRDS(ma_grid_data, paste0(PATH_SAVE_PARTITION_EVAP, "ma_basin_agreement_environments_grid_wise.rds"))

agreement_ma <- ma_grid_data[, .(area_agreement = sum(area), volume_agreement = sum(evap_volume)), .(ma_basin, rel_dataset_agreement, dist_dataset_agreement)]

agreement_ma[, `:=` (area_basin = sum(area_agreement),
                     volume_basin = sum(volume_agreement)), .(ma_basin)]

agreement_ma[, `:=` (area_fraction = area_agreement/area_basin,
                     volume_fraction = volume_agreement/volume_basin), ]

higher <- c("High", "Above average")

agreement_da_all <- agreement_ma[, {
  rel_high    <- rel_dataset_agreement == "High"
  rel_higher  <- rel_dataset_agreement %in% higher
  dist_high   <- dist_dataset_agreement == "High"
  dist_higher <- dist_dataset_agreement %in% higher
  joint_higher <- rel_higher & dist_higher

  .(
    rel_da_high        = sum(area_fraction[rel_high], na.rm = TRUE),
    rel_da_higher      = sum(area_fraction[rel_higher], na.rm = TRUE),
    dist_da_high       = sum(area_fraction[dist_high], na.rm = TRUE),
    dist_da_higher     = sum(area_fraction[dist_higher], na.rm = TRUE),
    joint_da_higher    = sum(area_fraction[joint_higher], na.rm = TRUE),

    rel_da_high_vol     = sum(volume_fraction[rel_high], na.rm = TRUE),
    rel_da_higher_vol   = sum(volume_fraction[rel_higher], na.rm = TRUE),
    dist_da_high_vol    = sum(volume_fraction[dist_high], na.rm = TRUE),
    dist_da_higher_vol  = sum(volume_fraction[dist_higher], na.rm = TRUE),
    joint_da_higher_vol = sum(volume_fraction[joint_higher], na.rm = TRUE)
  )
}, by = ma_basin]


saveRDS(agreement_da_all, paste0(PATH_SAVE_PARTITION_EVAP, "high_agreement_ma_basins_area.rds"))

# Marginal agreement classes for basin comparison figures ----------------------
class_fractions <- rbindlist(list(
  agreement_ma[, .(area_fraction = sum(area_fraction)), .(ma_basin, agreement_class = as.character(rel_dataset_agreement))][, metric := "magnitude"],
  agreement_ma[, .(area_fraction = sum(area_fraction)), .(ma_basin, agreement_class = as.character(dist_dataset_agreement))][, metric := "distribution"]
))
class_fractions[is.na(agreement_class), agreement_class := "Unavailable"]
saveRDS(class_fractions, file.path(PATH_SAVE_PARTITION_EVAP, "basin_agreement_class_fractions.rds"))
