# Folder setup on empty local/server trees, without production data or config ---
root <- normalizePath(Sys.getenv("ITHACA_REPO_ROOT", "."))
scratch <- tempfile("partition_evap_setup_")
dir.create(scratch)
original_directory <- getwd()
setwd(scratch)
initializer <- file.path(root, "projects/partition_evap/00_initialize.R")

for (location in c("local", "server")) {
  Sys.setenv(ITHACA_RUN_LOCATION = location)
  env <- new.env(parent = globalenv())
  # Substitute only the private server setup; use the actual shared path code.
  env$source <- function(file, ...) {
    if (identical(file, "source/main.R")) {
      env$PATH_SAVE <- file.path(scratch, "server data", "ithaca")
    } else sys.source(file.path(root, file), env)
    invisible(NULL)
  }
  sys.source(initializer, env)
  base_paths <- env$PARTITION_EVAP_BASE_PATHS
  stopifnot(all(dir.exists(base_paths)),
    dir.exists(file.path(base_paths[["PATH_SAVE_PARTITION_EVAP"]], "datasets_rds")))
  expected_base <- if (location == "local") "data/partition_evap/" else
    paste0(file.path(scratch, "server data", "ithaca"), "/partition_evap/")
  stopifnot(identical(env$PATH_SAVE_PARTITION_EVAP, expected_base))
  legacy_file <- file.path(expected_base, "paths.Rdata")
  saved_paths <- new.env(parent = emptyenv())
  load(legacy_file, saved_paths)
  stopifnot(identical(saved_paths$PATH_SAVE_PARTITION_EVAP, expected_base))

  # Repeated setup must preserve inputs and the existing legacy cache.
  input <- file.path(env$PATH_SAVE_PARTITION_EVAP_RAW, "existing_input.txt")
  writeLines("preserve this input", input)
  before <- tools::md5sum(c(input, legacy_file))
  sys.source(initializer, env)
  stopifnot(identical(before, tools::md5sum(c(input, legacy_file))))

  # The same initializer creates derived outputs after analysis configuration.
  env$source("source/partition_evap_analysis.R")
  derived <- env$PATH_SAVE_PARTITION_EVAP
  stopifnot(identical(env$PATH_SAVE_PARTITION_EVAP_INPUT, expected_base),
    identical(derived, paste0(expected_base, "analysis/without_etmonitor/")))
  sys.source(initializer, env)
  stopifnot(dir.exists(derived), dir.exists(env$PATH_SAVE_PARTITION_EVAP_TABLES),
    all(dir.exists(file.path(env$PATH_SAVE_PARTITION_EVAP_FIGURES, "manuscript",
      c("main", "si", "data", "online")))),
    identical(env$PATH_SAVE_PARTITION_EVAP, derived),
    identical(before, tools::md5sum(c(input, legacy_file))))
  # Reloading configuration and setup cannot nest analysis paths on a second run.
  env$source("source/partition_evap_analysis.R")
  sys.source(initializer, env)
  stopifnot(identical(env$PATH_SAVE_PARTITION_EVAP, derived))

  # A conflicting regular file must be reported and must not be overwritten.
  blocked <- file.path(scratch, paste0(location, "_blocked"))
  writeLines("keep", blocked)
  env$PATH_SAVE_PARTITION_EVAP_FIGURES <- blocked
  error <- tryCatch({sys.source(initializer, env); NULL}, error = identity)
  stopifnot(inherits(error, "error"),
    grepl("Could not create project folder", conditionMessage(error), fixed = TRUE),
    identical(readLines(blocked), "keep"))
}

# Both runners must use the shared initializer; no inline stable-folder setup.
for (runner in c("projects/partition_evap/run_analysis.R",
                 "projects/partition_evap/figures_manuscript/run_figures.R")) {
  code <- readLines(file.path(root, runner))
  config_line <- grep('source("source/partition_evap_analysis.R")', code, fixed = TRUE)
  setup_line <- grep('source("projects/partition_evap/00_initialize.R")', code, fixed = TRUE)
  stopifnot(length(config_line) == 1, length(setup_line) == 1,
    config_line < setup_line, !any(grepl("dir.create", code, fixed = TRUE)))
}
setwd(original_directory)
unlink(scratch, recursive = TRUE)
cat("Passed: fresh local/server folders, repeat setup, input/cache preservation, analysis paths, conflicting files and both runner entrypoints.\n")
