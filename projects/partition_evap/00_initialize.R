# Create the configured input and output folder structure --------------------
# Both runners load their configuration before sourcing this script.
# Direct execution sets up the original data folders from the shared configuration.
if (!exists("PARTITION_EVAP_BASE_PATHS", inherits = TRUE)) {
  source("source/partition_evap.R")
}

folders <- unique(c(unname(PARTITION_EVAP_BASE_PATHS),
  file.path(PARTITION_EVAP_BASE_PATHS[["PATH_SAVE_PARTITION_EVAP"]], "datasets_rds"),
  PATH_SAVE_PARTITION_EVAP, PATH_SAVE_PARTITION_EVAP_FIGURES, PATH_SAVE_PARTITION_EVAP_TABLES,
  file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "manuscript", c("main", "si", "data", "online"))))
for (folder in folders) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(folder)) stop("Could not create project folder: ", folder)
}

# Preserve existing legacy path files. New files always describe the original
# data folders, even when called with the remapped analysis output paths.
legacy_path_file <- file.path(PARTITION_EVAP_BASE_PATHS[["PATH_SAVE_PARTITION_EVAP"]], "paths.Rdata")
if (!file.exists(legacy_path_file)) {
  save(list = names(PARTITION_EVAP_BASE_PATHS), file = legacy_path_file,
    envir = list2env(as.list(PARTITION_EVAP_BASE_PATHS), parent = emptyenv()))
}
