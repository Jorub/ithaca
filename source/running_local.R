# Compatibility entrypoint; folder creation is shared with both runners.
# Select local/server paths through ITHACA_RUN_LOCATION as in the main workflow.
source("source/partition_evap.R")
source("projects/partition_evap/00_initialize.R")
