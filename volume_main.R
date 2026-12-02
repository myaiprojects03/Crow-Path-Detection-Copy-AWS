# =============================================================================
# volume_main.R — Entry point for the Roost Volume run
# =============================================================================
#
# Sums linear reflectivity Z by 16 compass sectors x 1 km rings around the
# roost for every scan in the event window, and writes one Excel workbook plus
# a settings_used file into output/volume/.
#
# Settings: modules/config/general/volume_config.R (roost preset, dates, window)
#           and the roost presets in modules/config/roosts/.
#
# Usage (from the project root):
#   Rscript volume_main.R
# Optional overrides (for quick tests):
#   Rscript volume_main.R [start YYYY-MM-DD] [end YYYY-MM-DD] ["Roost preset name"]
#
# Independent of main.R: does not detect streams, make maps or touch
# output/batch_results.xlsx.
# =============================================================================

# Each day's scans are read in a child process started by the run itself:
#   Rscript volume_main.R --day-worker <input.rds> <output.rds>
# (see volume_run_day_in_child in modules/volume/volume_pipeline.R)
args        <- commandArgs(trailingOnly = TRUE)
day_worker  <- length(args) >= 1 && args[1] == "--day-worker"

# 1. Setup dependencies (same as main.R; already checked by the main run)
if (!day_worker) source("Dependencies/install_deps.R")
suppressPackageStartupMessages({
  library(bioRad)
  library(sp)
  library(geosphere)
  library(suncalc)
  library(openxlsx)
  library(aws.s3)   # same as main.R: used by bioRad::download_pvolfiles
  library(rlang)    # same as main.R: provides %||%, which download_pvolfiles needs on R < 4.4
})
# Safety net in case rlang is not attached (base R has %||% only from R 4.4)
if (!exists("%||%")) `%||%` <- function(x, y) if (is.null(x)) y else x

# 2. Project configs and helpers
source("modules/config/general/roost_config.R")     # detection defaults + all roost presets
source("modules/config/general/volume_config.R")
source("modules/utils/utils.R")
source("modules/io/io.R")
source("Dependencies/batch_dependencies/suntimes.R")
source("modules/volume/volume_grid.R")
source("modules/volume/volume_pipeline.R")

# Child process: read one day's scans, hand the rows back, exit (frees the reader's memory)
if (day_worker) {
  p <- readRDS(args[2])
  load_roost_preset(p$preset_name)
  out <- tryCatch(volume_process_day(p), error = function(e) list(error = conditionMessage(e)))
  saveRDS(out, args[3])
  quit(save = "no", status = 0)
}

# 3. Resolve roost preset and dates (command line overrides the config)
date_start  <- if (length(args) >= 1) args[1] else VOLUME_START_DATE
date_end    <- if (length(args) >= 2) args[2] else VOLUME_END_DATE
preset_name <- if (length(args) >= 3) args[3] else VOLUME_ROOST_PRESET

if (!preset_name %in% names(ROOST_PRESETS)) {
  stop("Roost preset '", preset_name, "' not found. Available presets:\n  ",
       paste(sort(names(ROOST_PRESETS)), collapse = "\n  "))
}
load_roost_preset(preset_name)   # sets ROOST_LAT/LON, RADAR_ID, ELEVATION_DEG, RADAR_SUPPRESS_DIST_KM, ...

# 4. Run
run_volume(preset_name, date_start, date_end)
