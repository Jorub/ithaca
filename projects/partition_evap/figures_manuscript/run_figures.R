# Run manuscript figure entrypoints from the repository root ------------------
library(data.table)
source("source/partition_evap_analysis.R")
source("projects/partition_evap/00_initialize.R")
args <- commandArgs(trailingOnly = TRUE)
group <- if (length(args)) args[1] else "main"
stopifnot(group %in% c("main", "si", "all", "online"))
root <- "projects/partition_evap/figures_manuscript"
folders <- switch(group, main = "main", si = "si", all = c("main", "si"), online = "si")
scripts <- unlist(lapply(file.path(root, folders), list.files, pattern = "[.]R$", full.names = TRUE))
if (group == "online") {
  scripts <- scripts[grepl("_online_", basename(scripts))]
} else scripts <- scripts[!grepl("_online_", basename(scripts))]
scripts <- sort(scripts)
invisible(lapply(scripts, parse))
output_folder <- file.path(PATH_SAVE_PARTITION_EVAP_FIGURES, "manuscript")
run_stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
log_file <- file.path(output_folder, paste0("run_figures_", group, "_", run_stamp, ".csv"))
progress <- data.table(script = scripts, status = "pending", started = NA_character_,
  finished = NA_character_, seconds = NA_real_, N_warnings = 0L, error = NA_character_)
warning_log <- data.table(script = character(), message = character())
for (i in seq_along(scripts)) {
  script <- scripts[i]
  message("Rendering ", script)
  figure_started <- Sys.time()
  progress[i, `:=`(status = "running", started = as.character(figure_started))]
  fwrite(progress, log_file)
  tryCatch({
    figure_env <- new.env(parent = globalenv())
    withCallingHandlers(sys.source(script, envir = figure_env), warning = function(w) {
      warning_log <<- rbind(warning_log, data.table(script = script, message = conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
    progress[i, `:=`(status = "complete", finished = as.character(Sys.time()),
      seconds = as.numeric(difftime(Sys.time(), figure_started, units = "secs")),
      N_warnings = sum(warning_log$script == script))]
    rm(figure_env)
    invisible(gc())
  }, error = function(e) {
    progress[i, `:=`(status = "failed", finished = as.character(Sys.time()),
      error = conditionMessage(e))]
    fwrite(progress, log_file)
    fwrite(warning_log, sub("[.]csv$", "_warnings.csv", log_file))
    stop("Figure rendering stopped at ", script, ": ", conditionMessage(e), call. = FALSE)
  })
  fwrite(progress, log_file)
  fwrite(warning_log, sub("[.]csv$", "_warnings.csv", log_file))
}
message("Rendered ", length(scripts), " ", group, " entrypoints. Log: ", log_file)
