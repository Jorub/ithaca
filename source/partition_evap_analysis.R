# Analysis and manuscript configuration for the selected product ensemble ----
# The original setup remains available to raw-data preparation scripts.
source("source/partition_evap.R")
source("projects/partition_evap/analysis_settings.R")
source("source/partition_evap_statistics.R")
PATH_SAVE_PARTITION_EVAP_INPUT <- PATH_SAVE_PARTITION_EVAP
PATH_SAVE_PARTITION_EVAP <- paste0(PATH_SAVE_PARTITION_EVAP_INPUT,
                                  "analysis/", ANALYSIS_NAME, "/")
PATH_SAVE_PARTITION_EVAP_FIGURES <- paste0(PATH_SAVE_PARTITION_EVAP, "figures/")
PATH_SAVE_PARTITION_EVAP_TABLES <- paste0(PATH_SAVE_PARTITION_EVAP, "tables/")
