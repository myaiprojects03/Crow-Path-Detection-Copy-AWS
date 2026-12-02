# =============================================================================
# volume_pipeline.R — Roost Volume run
#
# For every radar scan in the event window on every date, sums linear
# reflectivity Z by 16 compass sectors x 1 km rings around the roost and
# writes one Excel workbook (Volume, Bucket Areas, Notes sheets) plus a
# settings_used text file into VOLUME_OUTPUT_DIR.
#
# Entry point: volume_main.R. Defines functions only.
# =============================================================================

EXCEL_MAX_ROWS <- 1048576L

# Radar archive buckets to try, in order (TDWR data may only be in the TDWR bucket)
volume_archive_buckets <- function(radar_id) {
  if (startsWith(radar_id, "T")) {
    c("unidata-nexrad-level2", "noaa-tdwr-spg-l2")      # TDWR (TIAD, TDCA)
  } else {
    c("unidata-nexrad-level2", "noaa-nexrad-level2")    # WSR-88D (KLWX, ...)
  }
}

# Time stamp in UTC and in the roost's local time zone
volume_fmt_time <- function(t) {
  paste0(format(t, "%Y-%m-%d %H:%M:%S", tz = "UTC"), " UTC  (",
         format(t, "%Y-%m-%d %H:%M:%S %Z", tz = LOCAL_TIMEZONE), ")")
}

# Download the scans for one window and return the local file paths
volume_fetch_scans <- function(window, radar_id, data_dir) {
  for (bucket in volume_archive_buckets(radar_id)) {
    tryCatch(
      bioRad::download_pvolfiles(date_min = window$start, date_max = window$end, radar = radar_id,
                                 directory = data_dir, overwrite = FALSE, bucket = bucket),
      error = function(e) message("  Bucket ", bucket, ": ", conditionMessage(e)))
    if (length(list_local_pvolfiles(data_dir, radar_id, window$start, window$end)) > 0) break
  }
  files <- list_local_pvolfiles(data_dir, radar_id, window$start, window$end)
  files[!grepl("_MDM", basename(files))]
}

# --- One day in its own R process ----------------------------------------------
# The NEXRAD file reader under bioRad leaks about 30 MB per scan, and that
# memory is only given back when R exits. A season (~4,000 scans) would need
# far more memory than the machine has, so each day's scans are read in a
# short-lived R process (volume_main.R --day-worker) and only the rows come back.

# Runs inside the child process: download and read one day's scans.
# p: list built by run_volume (window, data_dir, grid settings, files to exclude).
volume_process_day <- function(p) {
  files <- volume_fetch_scans(p$window, RADAR_ID, p$data_dir)
  files <- files[!basename(files) %in% p$exclude]
  message("  ", length(files), " scan file(s)")

  rows <- list(); skipped <- character(0); areas <- NULL
  for (f in files) {
    writeLines(basename(f), p$progress_file)   # lets the parent name a file that crashed R
    res <- tryCatch({
      scan <- suppressWarnings(read_scan_pixels(f, ELEVATION_DEG, NULL, p$grid_size_m,
                                                roost_lat = ROOST_LAT, roost_lon = ROOST_LON,
                                                reach_km = p$n_rings * p$ring_km))
      grid <- compute_volume_grid(scan$df, ROOST_LAT, ROOST_LON, scan$radar_lat, scan$radar_lon,
                                  n_rings = p$n_rings, ring_km = p$ring_km, grid_size_m = p$grid_size_m,
                                  radar_suppress_km = p$suppress_km, min_dbz = p$min_dbz)
      list(scan = scan, grid = grid, wx = weather_flag_for_scan(grid$pixels))
    }, error = function(e) {
      message("  Skipped ", basename(f), ": ", conditionMessage(e))
      skipped <<- c(skipped, paste0(basename(f), " (", conditionMessage(e), ")"))
      NULL
    })
    if (is.null(res)) next
    if (is.null(areas)) areas <- res$grid$area_km2

    meta <- data.frame(
      roost          = p$roost_label,
      radar          = RADAR_ID,
      scan_time_utc  = format(res$scan$scan_time, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      vcp            = res$scan$vcp,
      weather_flag   = res$wx$flag,
      event          = p$event,
      event_time_utc = format(p$window$event_time, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      compass        = COMPASS_16,
      stringsAsFactors = FALSE
    )
    rows[[length(rows) + 1]] <- cbind(meta, as.data.frame(round(res$grid$sum_z, 2), check.names = FALSE))
  }
  list(rows = if (length(rows) > 0) do.call(rbind, rows) else NULL, skipped = skipped, areas = areas)
}

# Runs in the main process: starts the child for one day and returns its result
# (list with rows, skipped, areas; or error). If R itself crashes on a damaged
# file, the day is retried without that file (up to max_attempts times).
volume_run_day_in_child <- function(p, max_attempts = 3L) {
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  main_script <- normalizePath("volume_main.R", mustWork = TRUE)
  crashed <- character(0)

  for (attempt in seq_len(max_attempts)) {
    p$exclude       <- crashed
    p$progress_file <- tempfile("volume_progress_", fileext = ".txt")
    in_file  <- tempfile("volume_day_in_",  fileext = ".rds")
    out_file <- tempfile("volume_day_out_", fileext = ".rds")
    saveRDS(p, in_file)

    status <- system2(rscript, c(shQuote(main_script), "--day-worker", shQuote(in_file), shQuote(out_file)))

    res       <- if (file.exists(out_file)) readRDS(out_file) else NULL
    last_file <- if (file.exists(p$progress_file)) readLines(p$progress_file, warn = FALSE)[1] else NA_character_
    unlink(c(in_file, out_file, p$progress_file))

    if (!is.null(res)) {
      if (length(crashed) > 0)
        res$skipped <- c(res$skipped, paste0(crashed, " (file crashed the radar reader)"))
      return(res)
    }
    if (is.na(last_file) || last_file %in% crashed) break
    message("  R stopped while reading ", last_file, " (exit status ", status,
            "): retrying the day without that file")
    crashed <- c(crashed, last_file)
  }
  list(error = sprintf("R process stopped (exit status %s)%s", status,
                       if (is.na(last_file)) " before reading any scan" else paste(" while reading", last_file)))
}

# Run the volume calculation for one roost preset and date range.
# The preset must already be loaded with load_roost_preset().
run_volume <- function(preset_name, date_start, date_end) {

  date_start <- as.Date(date_start)
  date_end   <- as.Date(date_end)
  if (date_end < date_start) stop("VOLUME_END_DATE is before VOLUME_START_DATE.")
  dates <- seq(date_start, date_end, by = "day")

  # --- Settings (roost preset + volume_config.R) ----------------------------
  roost_label <- sub(paste0("\\s+", RADAR_ID, "$"), "", ROOST_NAME, ignore.case = TRUE)
  event       <- VOLUME_EVENT
  start_off   <- VOLUME_START_OFFSET_MIN
  end_off     <- VOLUME_END_OFFSET_MIN
  ring_km     <- VOLUME_RING_KM
  max_dist_km <- VOLUME_MAX_DIST_KM
  if (!is.numeric(max_dist_km) || max_dist_km <= 0 || !is.numeric(ring_km) || ring_km <= 0)
    stop("VOLUME_MAX_DIST_KM and VOLUME_RING_KM must be positive numbers.")
  n_rings     <- as.integer(round(max_dist_km / ring_km))
  if (abs(n_rings * ring_km - max_dist_km) > 1e-9)
    stop(sprintf("VOLUME_MAX_DIST_KM (%g) must be a whole multiple of VOLUME_RING_KM (%g).",
                 max_dist_km, ring_km))
  grid_size_m <- VOLUME_GRID_SIZE_M
  suppress_km <- if (exists("RADAR_SUPPRESS_DIST_KM")) RADAR_SUPPRESS_DIST_KM else 0
  min_dbz     <- MAP_DBZH_TRANSPARENT_BELOW      # cut-off from the roost preset
  data_dir    <- VOLUME_DATA_DIR
  keep_pvol   <- VOLUME_KEEP_PVOL_FILES

  dir.create(data_dir,          recursive = TRUE, showWarnings = FALSE)
  dir.create(VOLUME_OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
  out_file <- file.path(VOLUME_OUTPUT_DIR,
                        sprintf("roost_volume_%s_%s_to_%s.xlsx",
                                gsub("[^A-Za-z0-9]+", "_", ROOST_NAME),
                                format(date_start, "%Y%m%d"), format(date_end, "%Y%m%d")))
  settings_file <- sub("\\.xlsx$", "_settings_used.txt", out_file)

  message("\n=========================================================")
  message("ROOST VOLUME RUN")
  message("  Roost preset: ", preset_name, " (", ROOST_LAT, ", ", ROOST_LON, ")")
  message("  Radar:        ", RADAR_ID, " ", RADAR_NAME, " | elevation ", ELEVATION_DEG, " deg")
  message("  Suppression:  ", suppress_km, " km | cut-off ", min_dbz, " dBZ")
  message("  Dates:        ", date_start, " to ", date_end, " | ", event, " ", start_off,
          " to ", sprintf("%+d", as.integer(end_off)), " min")
  message("  Output:       ", out_file)
  message("=========================================================")

  run_started   <- Sys.time()
  skipped_scans <- character(0)
  day_log       <- character(0)
  n_scans       <- 0L
  next_row      <- 1L

  # --- Settings file: written at the start ("running"), rewritten at the end
  write_settings <- function(status, finished = NULL) {
    lines <- c(
      "Roost Volume Run - Settings Used",
      "================================",
      paste("Run status             =", status),
      paste("Run started            =", volume_fmt_time(run_started)),
      paste("Run finished           =", if (is.null(finished)) "-" else volume_fmt_time(finished)),
      paste("Run duration           =", if (is.null(finished)) "-" else
        sprintf("%.1f minutes", as.numeric(difftime(finished, run_started, units = "mins")))),
      paste("Machine                =", Sys.info()[["nodename"]]),
      paste("Output file            =", basename(out_file)),
      "",
      "Roost and radar",
      paste("ROOST_PRESET           =", preset_name),
      paste("ROOST_LAT              =", ROOST_LAT),
      paste("ROOST_LON              =", ROOST_LON),
      paste("RADAR_ID               =", RADAR_ID),
      paste("ELEVATION_DEG          =", ELEVATION_DEG),
      paste("RADAR_SUPPRESS_DIST_KM =", suppress_km),
      "",
      "Dates and window",
      paste("DATE_START             =", date_start),
      paste("DATE_END               =", date_end),
      paste("EVENT                  =", event),
      paste("START_OFFSET_MIN       =", start_off),
      paste("END_OFFSET_MIN         =", end_off),
      "",
      "Grid and values",
      paste("MAX_DIST_KM            =", max_dist_km),
      paste("N_RINGS                =", n_rings),
      paste("RING_KM                =", ring_km),
      paste("GRID_SIZE_M            =", grid_size_m),
      paste("COMPASS_SECTORS        =", "16 (22.5 deg each, N centred on 0 deg)"),
      paste("VALUES                 =", "summed linear reflectivity Z = 10^(dBZ/10), mm^6/m^3"),
      paste("MIN_DBZ_SUM (cut-off)  =", min_dbz),
      "",
      "Weather flag",
      paste("DETECTION_MIN_DIST_KM  =", DETECTION_MIN_DIST_KM),
      paste("DETECTION_MAX_DIST_KM  =", DETECTION_MAX_DIST_KM),
      paste("WEATHER_COVERAGE_DBZH_MIN    =", WEATHER_COVERAGE_DBZH_MIN),
      paste("MAX_ANNULUS_WEATHER_COVERAGE =", MAX_ANNULUS_WEATHER_COVERAGE),
      "",
      "Results",
      paste("Scans processed        =", n_scans),
      paste("Data rows written      =", max(next_row - 2L, 0L)),
      paste("Scans skipped          =", length(skipped_scans)),
      if (length(skipped_scans) > 0) paste("  -", skipped_scans),
      if (length(day_log) > 0) c("", "Per day", paste(" ", day_log))
    )
    writeLines(lines, settings_file)
  }
  write_settings("running")

  # --- Workbook ---------------------------------------------------------------
  header_style <- openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = "#2C3E50", halign = "CENTER",
                                        textDecoration = "bold", border = "Bottom", borderColour = "#AAAAAA")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Volume")
  openxlsx::addWorksheet(wb, "Bucket Areas")
  openxlsx::addWorksheet(wb, "Notes")
  openxlsx::writeData(wb, "Notes", data.frame(Notes = c(
    sprintf("Ring columns 1-%d hold summed linear reflectivity Z (mm^6/m^3) for each compass sector and %g km ring.",
            n_rings, ring_km),
    "Each pixel is converted with Z = 10^(dBZ/10) before summing, so the values are additive.",
    sprintf("Only pixels of %g dBZ and above are counted (the same echoes shown on the radar maps).", min_dbz),
    "Blank cell = no echo in that bucket. Pixels within the radar suppression zone are excluded.",
    "Bucket areas (km2) are on the Bucket Areas sheet.",
    "",
    paste("Roost preset:", preset_name, "| radar", RADAR_ID),
    paste("Dates:", date_start, "to", date_end, "|", event, start_off, "to",
          sprintf("%+d", as.integer(end_off)), "minutes"),
    paste("Run started:", volume_fmt_time(run_started)),
    "Run finished: (in progress)",        # row 11, filled in at the end of the run
    paste("Full settings:", basename(settings_file)))))
  openxlsx::setColWidths(wb, "Notes", cols = 1, widths = 110)
  openxlsx::freezePane(wb, "Volume", firstRow = TRUE, firstCol = FALSE)

  save_wb <- function() {
    tryCatch(openxlsx::saveWorkbook(wb, out_file, overwrite = TRUE), error = function(e) {
      stop("Cannot save ", out_file, " (is it open in Excel?): ", conditionMessage(e))
    })
  }

  areas_done <- FALSE
  row_limit_hit <- FALSE

  # --- Main loop: one date at a time ----------------------------------------
  for (d in seq_along(dates)) {
    day <- dates[d]
    window <- get_scan_window(day, ROOST_LAT, ROOST_LON, event, start_off, end_off)
    if (is.na(window$start) || is.na(window$end)) {
      message("\n[", d, "/", length(dates), "] ", day, ": could not compute ", event, " time, skipped")
      day_log <- c(day_log, sprintf("%s: no %s time, skipped", day, event))
      next
    }
    message(sprintf("\n[%s] [%d/%d] %s  %s %s UTC  window %s - %s UTC",
                    format(Sys.time(), "%Y-%m-%d %H:%M:%S"), d, length(dates), day, event,
                    format(window$event_time, "%H:%M", tz = "UTC"),
                    format(window$start, "%H:%M", tz = "UTC"), format(window$end, "%H:%M", tz = "UTC")))

    # Read the day's scans in a separate R process (see volume_run_day_in_child)
    day_res <- volume_run_day_in_child(list(
      preset_name = preset_name, window = window, data_dir = data_dir,
      roost_label = roost_label, event = event, n_rings = n_rings, ring_km = ring_km,
      grid_size_m = grid_size_m, suppress_km = suppress_km, min_dbz = min_dbz))
    if (!is.null(day_res$error)) {
      message("  Day failed: ", day_res$error)
      day_log <- c(day_log, sprintf("%s: FAILED (%s) - rerun this date", day, day_res$error))
      write_settings("running")
      if (!keep_pvol) unlink(file.path(data_dir, format(day, "%Y"), format(day, "%m"), format(day, "%d")),
                             recursive = TRUE)
      next
    }
    if (length(day_res$skipped) > 0) skipped_scans <- c(skipped_scans, day_res$skipped)
    day_df   <- day_res$rows
    n_day    <- if (is.null(day_df)) 0L else nrow(day_df) %/% 16L

    if (n_day > 0) {
      # Bucket Areas sheet: geometry is fixed, so it is written once
      if (!areas_done) {
        areas <- data.frame(compass = COMPASS_16, round(day_res$areas, 2), check.names = FALSE)
        openxlsx::writeData(wb, "Bucket Areas",
                            sprintf("Area covered by each compass sector and distance ring (km2). Column 1 = 0-%g km from roost, column %d = %g-%g km.",
                                    ring_km, n_rings, (n_rings - 1) * ring_km, n_rings * ring_km),
                            startRow = 1, startCol = 1)
        openxlsx::writeData(wb, "Bucket Areas", areas, startRow = 3, headerStyle = header_style)
        openxlsx::freezePane(wb, "Bucket Areas", firstActiveRow = 4, firstActiveCol = 2)
        areas_done <- TRUE
      }

      last_row <- (if (next_row == 1L) 1L else next_row - 1L) + nrow(day_df)
      if (last_row > EXCEL_MAX_ROWS) {
        message("  Excel row limit (", EXCEL_MAX_ROWS, ") reached: stopping at ", day,
                ". Run the remaining dates as a separate run.")
        day_log <- c(day_log, sprintf("%s: Excel row limit reached, run stopped here", day))
        row_limit_hit <- TRUE
        break
      }
      n_scans <- n_scans + n_day
      if (next_row == 1L) {
        openxlsx::writeData(wb, "Volume", day_df, startRow = 1, headerStyle = header_style)
        next_row <- nrow(day_df) + 2L
      } else {
        openxlsx::writeData(wb, "Volume", day_df, startRow = next_row, colNames = FALSE)
        next_row <- next_row + nrow(day_df)
      }
      save_wb()   # once per day, so a stopped run keeps the days already done
    }
    day_log <- c(day_log, sprintf("%s: %d scan(s), %d row(s)", day, n_day, 16L * n_day))
    message("  Wrote ", 16L * n_day, " row(s)")
    write_settings("running")

    if (!keep_pvol) {
      unlink(file.path(data_dir, format(day, "%Y"), format(day, "%m"), format(day, "%d")), recursive = TRUE)
    }
  }

  # --- Finish -----------------------------------------------------------------
  if (!keep_pvol) {
    # Remove the empty year/month folders left after the daily deletes
    subdirs <- list.dirs(data_dir, recursive = TRUE, full.names = TRUE)[-1]
    for (sd in subdirs[order(-nchar(subdirs))]) {
      if (length(list.files(sd, recursive = TRUE)) == 0) unlink(sd, recursive = TRUE)
    }
  }
  openxlsx::setColWidths(wb, "Volume", cols = 1:7, widths = "auto")
  openxlsx::setColWidths(wb, "Volume", cols = 8:(8 + n_rings), widths = 8)
  run_finished <- Sys.time()
  openxlsx::writeData(wb, "Notes", paste("Run finished:", volume_fmt_time(run_finished)), startRow = 11, startCol = 1)
  save_wb()
  write_settings(if (row_limit_hit) "stopped at Excel row limit" else "completed", run_finished)

  message("\nDone: ", n_scans, " scans, ", max(next_row - 2L, 0L), " data rows, ",
          length(skipped_scans), " scan(s) skipped")
  message("Output:   ", normalizePath(out_file, winslash = "/"))
  message("Settings: ", normalizePath(settings_file, winslash = "/"))
  invisible(out_file)
}
