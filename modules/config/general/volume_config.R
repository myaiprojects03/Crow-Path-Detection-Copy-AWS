# =============================================================================
# volume_config.R — Roost Volume run settings
#
# Summed reflectivity by compass sector and distance ring around the roost.
# Works like batch_config.R: pick a roost preset and a date range, then run
#   Rscript volume_main.R
# The run can be stopped and restarted at any time: days already finished are
# kept (output/volume/parts/) and only the missing days are processed.
# =============================================================================

# Roost preset to run. Any preset from modules/config/roosts/ or
# custom_roost_presets.R can be used, for example:
#   "North Bethesda Montrose KLWX"   (default, Montrose roost on KLWX)
#   "North Bethesda Montrose TIAD"   (Montrose roost on TIAD)
#   "North Bethesda KLWX", "North Bethesda TIAD"
#   "Shirlington VA"                 (TDCA)
# The preset supplies the roost location, radar, scan angle, radar
# suppression distance, dBZ cut-off (MAP_DBZH_TRANSPARENT_BELOW) and the
# weather-flag distances, exactly as in the main pipeline.
VOLUME_ROOST_PRESET <- "North Bethesda Montrose KLWX"

# Date range. Only the months in VOLUME_MONTHS are processed inside it.
# (First run with the client: 2025-10-01 to 2026-04-30, all months, -120 / +20.)
VOLUME_START_DATE <- "1991-12-01"   # YYYY-MM-DD
VOLUME_END_DATE   <- "2026-01-31"   # YYYY-MM-DD
VOLUME_MONTHS     <- c(12, 1)       # months to include (12 = December, 1 = January); NULL = all months

# Time window around the solar event
VOLUME_EVENT            <- "sunset"   # "sunset" or "sunrise"
VOLUME_START_OFFSET_MIN <- -110L      # minutes before the event
VOLUME_END_OFFSET_MIN   <- 10L        # minutes after the event

# Grid
VOLUME_MAX_DIST_KM <- 40     # how far out from the roost to measure (km); shrink to e.g. 20 or 30
VOLUME_RING_KM     <- 1      # width of each distance ring (km); rings = VOLUME_MAX_DIST_KM / VOLUME_RING_KM
VOLUME_GRID_SIZE_M <- 500    # same pixel size for every roost so sums are comparable

# Parallel processing
VOLUME_PARALLEL_RUNS   <- 6    # days processed at the same time (one CPU core each).
                               # c6i.4xlarge has 8 cores: 6 leaves 2 free. Use 1 for one at a time.
VOLUME_DAY_TIMEOUT_MIN <- 30   # a day taking longer than this is stopped and retried
VOLUME_MAX_ATTEMPTS    <- 3    # tries per day before it is marked FAILED (rerun to retry)

# Folders
VOLUME_OUTPUT_DIR <- "output/volume"          # final Excel + settings_used file; parts/ holds finished days
VOLUME_DATA_DIR   <- "data/data_pvol_volume"  # own download folder, kept apart from the
                                              # main pipeline's data/data_pvol cleanup

# Storage
VOLUME_KEEP_PVOL_FILES <- FALSE   # delete each day's radar files after processing
