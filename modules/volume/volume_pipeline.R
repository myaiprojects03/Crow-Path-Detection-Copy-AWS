# =============================================================================
# volume_pipeline.R — Roost Volume run
#
# For every radar scan in the event window on every selected day, sums linear
# reflectivity Z by 16 compass sectors x distance rings around the roost.
#
# How a run works (entry point: volume_main.R):
#   1. The days to process are the dates in VOLUME_START_DATE..VOLUME_END_DATE
#      that fall in VOLUME_MONTHS.
#   2. Up to VOLUME_PARALLEL_RUNS days are processed at the same time, each in
#      its own short-lived R process ("volume_main.R --day-worker"). The NEXRAD
#      reader under bioRad leaks ~30 MB per scan that is only freed when R
#      exits, so short-lived processes keep memory flat however long the run.
#   3. Each finished day is saved on its own in output/volume/parts/<run>/days/.
#      A stopped or restarted run skips the days already saved.
#   4. At the end all days are joined into one Excel workbook (Volume, Bucket
#      Areas, Notes, Seasons) plus a settings_used text file.
#
# Defines functions only.
# =============================================================================

EXCEL_MAX_ROWS <- 1048576L

# Config value with a default (for settings added after older config copies)
volume_cfg_value <- function(name, default) if (exists(name)) get(name) else default

# Radar archive buckets to try, in order (TDWR data may only be in the TDWR bucket)
volume_archive_buckets <- function(radar_id) {
  if (startsWith(radar_id, "T")) {
    c("unidata-nexrad-level2", "noaa-tdwr-spg-l2")      # TDWR (TIAD, TDCA)
  } else {
    "unidata-nexrad-level2"     # WSR-88D (KLWX, ...): full archive 1991-today.
                                # (The old noaa-nexrad-level2 bucket now refuses access.)
  }
}

# Time stamp in UTC and in the roost's local time zone
volume_fmt_time <- function(t) {
  paste0(format(t, "%Y-%m-%d %H:%M:%S", tz = "UTC"), " UTC  (",
         format(t, "%Y-%m-%d %H:%M:%S %Z", tz = LOCAL_TIMEZONE), ")")
}

# Winter season label for each date: July-June, e.g. 1995-12-05 and 1996-01-10 -> "1995-96"
volume_season_label <- function(days) {
  y <- as.integer(format(days, "%Y"))
  m <- as.integer(format(days, "%m"))
  s <- ifelse(m >= 7L, y, y - 1L)
  sprintf("%d-%02d", s, (s + 1L) %% 100L)
}

# Download the scans for one window and return the local file paths.
# "No data in the archive" is only a warning in bioRad and gives zero files;
# a connection failure is an error. The day only counts as a download failure
# (and is retried) if no archive answered at all. If one archive answered
# "no data", the day is genuinely empty, even if another archive failed.
volume_fetch_scans <- function(window, radar_id, data_dir) {
  errors <- character(0); answered <- FALSE
  for (bucket in volume_archive_buckets(radar_id)) {
    ok <- tryCatch({
      bioRad::download_pvolfiles(date_min = window$start, date_max = window$end, radar = radar_id,
                                 directory = data_dir, overwrite = FALSE, bucket = bucket)
      TRUE
    }, error = function(e) {
      message("  Bucket ", bucket, ": ", conditionMessage(e))
      errors <<- c(errors, paste0(bucket, ": ", conditionMessage(e)))
      FALSE
    })
    answered <- answered || ok
    if (length(list_local_pvolfiles(data_dir, radar_id, window$start, window$end)) > 0) break
  }
  files <- list_local_pvolfiles(data_dir, radar_id, window$start, window$end)
  files <- files[!grepl("_MDM", basename(files))]
  if (length(files) == 0 && !answered)
    stop("download failed (", paste(errors, collapse = "; "), ")")
  files
}

# =============================================================================
# Run settings
# =============================================================================

# Collects every setting for one run (roost preset must already be loaded).
volume_run_config <- function(preset_name, date_start, date_end) {
  date_start <- as.Date(date_start)
  date_end   <- as.Date(date_end)
  if (is.na(date_start) || is.na(date_end)) stop("Dates must be YYYY-MM-DD.")
  if (date_end < date_start) stop("VOLUME_END_DATE is before VOLUME_START_DATE.")

  ring_km     <- VOLUME_RING_KM
  max_dist_km <- VOLUME_MAX_DIST_KM
  if (!is.numeric(max_dist_km) || max_dist_km <= 0 || !is.numeric(ring_km) || ring_km <= 0)
    stop("VOLUME_MAX_DIST_KM and VOLUME_RING_KM must be positive numbers.")
  n_rings <- as.integer(round(max_dist_km / ring_km))
  if (abs(n_rings * ring_km - max_dist_km) > 1e-9)
    stop(sprintf("VOLUME_MAX_DIST_KM (%g) must be a whole multiple of VOLUME_RING_KM (%g).",
                 max_dist_km, ring_km))

  months <- volume_cfg_value("VOLUME_MONTHS", NULL)
  if (!is.null(months)) {
    months <- as.integer(months)
    if (any(is.na(months) | months < 1L | months > 12L)) stop("VOLUME_MONTHS must be month numbers 1-12.")
  }
  days <- seq(date_start, date_end, by = "day")
  if (!is.null(months)) days <- days[as.integer(format(days, "%m")) %in% months]
  if (length(days) == 0) stop("No days in the date range fall in VOLUME_MONTHS.")

  month_tag <- if (is.null(months)) "" else paste0("_", paste(month.abb[months], collapse = ""))
  run_name  <- sprintf("roost_volume_%s%s_%s_to_%s", gsub("[^A-Za-z0-9]+", "_", ROOST_NAME), month_tag,
                       format(date_start, "%Y%m%d"), format(date_end, "%Y%m%d"))

  list(
    preset_name  = preset_name,
    roost_label  = sub(paste0("\\s+", RADAR_ID, "$"), "", ROOST_NAME, ignore.case = TRUE),
    radar_id     = RADAR_ID,
    roost_lat    = ROOST_LAT,
    roost_lon    = ROOST_LON,
    elevation    = ELEVATION_DEG,
    date_start   = date_start,
    date_end     = date_end,
    months       = months,
    days         = days,
    event        = VOLUME_EVENT,
    start_off    = VOLUME_START_OFFSET_MIN,
    end_off      = VOLUME_END_OFFSET_MIN,
    max_dist_km  = max_dist_km,
    n_rings      = n_rings,
    ring_km      = ring_km,
    grid_size_m  = VOLUME_GRID_SIZE_M,
    suppress_km  = if (exists("RADAR_SUPPRESS_DIST_KM")) RADAR_SUPPRESS_DIST_KM else 0,
    min_dbz      = MAP_DBZH_TRANSPARENT_BELOW,           # cut-off from the roost preset
    n_parallel   = max(1L, as.integer(volume_cfg_value("VOLUME_PARALLEL_RUNS", 1L))),
    timeout_min  = as.numeric(volume_cfg_value("VOLUME_DAY_TIMEOUT_MIN", 30)),
    max_attempts = max(1L, as.integer(volume_cfg_value("VOLUME_MAX_ATTEMPTS", 3L))),
    data_dir     = VOLUME_DATA_DIR,
    keep_pvol    = isTRUE(VOLUME_KEEP_PVOL_FILES),
    run_name     = run_name,
    out_file     = file.path(VOLUME_OUTPUT_DIR, paste0(run_name, ".xlsx")),
    settings_file = file.path(VOLUME_OUTPUT_DIR, paste0(run_name, "_settings_used.txt")),
    parts_dir    = file.path(VOLUME_OUTPUT_DIR, "parts", run_name)
  )
}

# Settings that change the numbers. Saved days are only reused when these match.
volume_fingerprint <- function(cfg) {
  cfg[c("preset_name", "radar_id", "roost_lat", "roost_lon", "elevation", "event", "start_off",
        "end_off", "n_rings", "ring_km", "grid_size_m", "suppress_km", "min_dbz")]
}

volume_day_file <- function(cfg, day) file.path(cfg$parts_dir, "days", paste0(format(day), ".rds"))

# =============================================================================
# One day (runs inside the child process)
# =============================================================================

# Download and read one day's scans. p: list built by volume_start_worker().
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
  list(rows = if (length(rows) > 0) do.call(rbind, rows) else NULL,
       skipped = skipped, areas = areas, n_files = length(files))
}

# =============================================================================
# Worker pool (runs in the main process)
# =============================================================================

# Start the child process for one day. job: list(day, window, attempt, exclude).
volume_start_worker <- function(cfg, job) {
  tag      <- format(job$day)
  work_dir <- file.path(cfg$data_dir, "work", tag)      # own download folder per day
  dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)

  w <- c(job, list(
    work_dir      = work_dir,
    in_file       = tempfile(paste0("volume_in_", tag, "_"), fileext = ".rds"),
    out_file      = tempfile(paste0("volume_out_", tag, "_"), fileext = ".rds"),
    progress_file = tempfile(paste0("volume_progress_", tag, "_"), fileext = ".txt"),
    log_file      = file.path(cfg$parts_dir, "logs", paste0(tag, ".log")),
    started       = Sys.time()
  ))
  saveRDS(list(
    preset_name = cfg$preset_name, window = job$window, data_dir = work_dir,
    roost_label = cfg$roost_label, event = cfg$event, n_rings = cfg$n_rings, ring_km = cfg$ring_km,
    grid_size_m = cfg$grid_size_m, suppress_km = cfg$suppress_km, min_dbz = cfg$min_dbz,
    exclude = job$exclude, progress_file = w$progress_file), w$in_file)

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  w$proc <- processx::process$new(
    rscript, c(normalizePath("volume_main.R", mustWork = TRUE), "--day-worker", w$in_file, w$out_file),
    stdout = w$log_file, stderr = "2>&1", cleanup = TRUE)
  w
}

# Handle a child that has exited (or timed out). Returns
#   list(outcome = "done", rec)       day saved
#   list(outcome = "retry", job, reason)
#   list(outcome = "failed", reason)  left unsaved, so a rerun tries it again
volume_finish_worker <- function(cfg, w, timed_out = FALSE) {
  if (timed_out) { try(w$proc$kill(), silent = TRUE) }
  exit_status <- if (timed_out) NA else w$proc$get_exit_status()
  res <- if (!timed_out && file.exists(w$out_file)) tryCatch(readRDS(w$out_file), error = function(e) NULL) else NULL
  last_file <- if (file.exists(w$progress_file)) readLines(w$progress_file, warn = FALSE)[1] else NA_character_
  unlink(c(w$in_file, w$out_file, w$progress_file))

  if (!is.null(res) && is.null(res$error)) {
    rows    <- res$rows
    n_scans <- if (is.null(rows)) 0L else nrow(rows) %/% 16L
    skipped <- c(res$skipped,
                 if (length(w$exclude) > 0) paste0(w$exclude, " (stopped the radar reader; left out)"))
    rec <- list(day = w$day, season = volume_season_label(w$day),
                status = if (res$n_files == 0 && length(w$exclude) == 0) "no data in archive" else "ok",
                n_files = res$n_files + length(w$exclude), n_scans = n_scans, rows = rows,
                skipped = skipped, areas = res$areas, attempts = w$attempt, finished = Sys.time())
    day_file <- volume_day_file(cfg, w$day)
    tmp <- paste0(day_file, ".tmp")
    saveRDS(rec, tmp)
    file.rename(tmp, day_file)                       # appears only when complete
    unlink(w$log_file)
    if (!cfg$keep_pvol) unlink(w$work_dir, recursive = TRUE)
    return(list(outcome = "done", rec = rec))
  }

  reason <- if (timed_out) {
    sprintf("took longer than %g min", cfg$timeout_min)
  } else if (!is.null(res)) {
    res$error
  } else {
    sprintf("R stopped (exit status %s)%s", exit_status,
            if (is.na(last_file)) "" else paste(" while reading", last_file))
  }
  # Always remove the day's download folder; a retry downloads afresh
  if (!cfg$keep_pvol) unlink(w$work_dir, recursive = TRUE)

  if (w$attempt < cfg$max_attempts) {
    job <- w[c("day", "window", "attempt", "exclude")]
    # R itself stopped mid-file (crash or hang): leave that file out next time
    if (is.null(res) && !is.na(last_file) && !(last_file %in% job$exclude))
      job$exclude <- c(job$exclude, last_file)
    job$attempt <- job$attempt + 1L
    return(list(outcome = "retry", job = job, reason = reason))
  }
  list(outcome = "failed", reason = reason)
}

# Settings / progress text file (rewritten as the run goes)
volume_write_settings <- function(cfg, st, season_summary = NULL) {
  dur <- function(a, b) sprintf("%.1f hours", as.numeric(difftime(b, a, units = "hours")))
  lines <- c(
    "Roost Volume Run - Settings Used",
    "================================",
    paste("Run status             =", st$status),
    paste("Run started            =", volume_fmt_time(st$started)),
    paste("Run finished           =", if (is.null(st$finished)) "-" else volume_fmt_time(st$finished)),
    paste("Run duration           =", if (is.null(st$finished)) "-" else dur(st$started, st$finished)),
    paste("Machine                =", Sys.info()[["nodename"]]),
    paste("Parallel runs          =", cfg$n_parallel),
    paste("Output file            =", basename(cfg$out_file)),
    paste("Finished days folder   =", cfg$parts_dir),
    "",
    "Roost and radar",
    paste("ROOST_PRESET           =", cfg$preset_name),
    paste("ROOST_LAT              =", cfg$roost_lat),
    paste("ROOST_LON              =", cfg$roost_lon),
    paste("RADAR_ID               =", cfg$radar_id),
    paste("ELEVATION_DEG          =", cfg$elevation),
    paste("RADAR_SUPPRESS_DIST_KM =", cfg$suppress_km),
    "",
    "Dates and window",
    paste("DATE_START             =", cfg$date_start),
    paste("DATE_END               =", cfg$date_end),
    paste("MONTHS                 =", if (is.null(cfg$months)) "all" else paste(month.abb[cfg$months], collapse = ", ")),
    paste("DAYS IN RUN            =", length(cfg$days)),
    paste("EVENT                  =", cfg$event),
    paste("START_OFFSET_MIN       =", cfg$start_off),
    paste("END_OFFSET_MIN         =", cfg$end_off),
    "",
    "Grid and values",
    paste("MAX_DIST_KM            =", cfg$max_dist_km),
    paste("N_RINGS                =", cfg$n_rings),
    paste("RING_KM                =", cfg$ring_km),
    paste("GRID_SIZE_M            =", cfg$grid_size_m),
    paste("COMPASS_SECTORS        =", "16 (22.5 deg each, N centred on 0 deg)"),
    paste("VALUES                 =", "summed linear reflectivity Z = 10^(dBZ/10), mm^6/m^3"),
    paste("MIN_DBZ_SUM (cut-off)  =", cfg$min_dbz),
    "",
    "Weather flag",
    paste("DETECTION_MIN_DIST_KM  =", DETECTION_MIN_DIST_KM),
    paste("DETECTION_MAX_DIST_KM  =", DETECTION_MAX_DIST_KM),
    paste("WEATHER_COVERAGE_DBZH_MIN    =", WEATHER_COVERAGE_DBZH_MIN),
    paste("MAX_ANNULUS_WEATHER_COVERAGE =", MAX_ANNULUS_WEATHER_COVERAGE),
    "",
    "Progress",
    paste("Days finished          =", st$n_done, "of", length(cfg$days),
          sprintf("(%d done earlier, %d in this session)", st$n_done_before, st$n_done - st$n_done_before)),
    paste("Days failed            =", length(st$failed),
          if (length(st$failed) > 0) "(run the same command again to retry them)" else ""),
    if (length(st$failed) > 0) paste("  -", names(st$failed), ":", unlist(st$failed)),
    paste("Scans processed        =", st$n_scans),
    paste("Data rows              =", 16L * st$n_scans),
    paste("Scans skipped          =", length(st$skipped)),
    if (length(st$skipped) > 0) paste("  -", st$skipped),
    if (!is.null(season_summary)) c("", "Per season",
      sprintf("  %s: %d of %d days with data, %d scans, %d skipped, %d not finished",
              season_summary$season, season_summary$days_with_data, season_summary$days_in_run,
              season_summary$scans, season_summary$scans_skipped, season_summary$days_not_finished))
  )
  writeLines(lines, cfg$settings_file)
}

# =============================================================================
# Whole run
# =============================================================================

# Process every day of the run (skipping saved days), then build the Excel file.
run_volume <- function(preset_name, date_start, date_end) {
  cfg <- volume_run_config(preset_name, date_start, date_end)
  if (cfg$n_parallel > 1 && !requireNamespace("processx", quietly = TRUE))
    stop("Package 'processx' is needed (install.packages('processx')).")

  dir.create(cfg$data_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(cfg$parts_dir, "days"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(cfg$parts_dir, "logs"), recursive = TRUE, showWarnings = FALSE)
  # Clear leftovers from a run that was stopped: day download folders and old day logs
  if (!cfg$keep_pvol) unlink(file.path(cfg$data_dir, "work"), recursive = TRUE)
  unlink(list.files(file.path(cfg$parts_dir, "logs"), full.names = TRUE))

  # Saved days are only reused if they were made with the same settings
  fp_file <- file.path(cfg$parts_dir, "run_settings.rds")
  if (file.exists(fp_file)) {
    if (!identical(readRDS(fp_file), volume_fingerprint(cfg)))
      stop("The finished days in ", cfg$parts_dir, " were made with different settings ",
           "(window, grid, cut-off or roost). Delete that folder to start again, or restore the settings.")
  } else {
    saveRDS(volume_fingerprint(cfg), fp_file)
  }

  done_before <- file.exists(volume_day_file(cfg, cfg$days))
  todo        <- cfg$days[!done_before]

  message("\n=========================================================")
  message("ROOST VOLUME RUN")
  message("  Roost preset: ", preset_name, " (", cfg$roost_lat, ", ", cfg$roost_lon, ")")
  message("  Radar:        ", cfg$radar_id, " ", RADAR_NAME, " | elevation ", cfg$elevation, " deg")
  message("  Suppression:  ", cfg$suppress_km, " km | cut-off ", cfg$min_dbz, " dBZ")
  message("  Dates:        ", cfg$date_start, " to ", cfg$date_end,
          if (!is.null(cfg$months)) paste0(" | months ", paste(month.abb[cfg$months], collapse = ", ")),
          " | ", cfg$event, " ", cfg$start_off, " to ", sprintf("%+d", as.integer(cfg$end_off)), " min")
  message("  Days:         ", length(cfg$days), " in run, ", sum(done_before), " already done, ",
          length(todo), " to process | ", cfg$n_parallel, " at a time")
  message("  Output:       ", cfg$out_file)
  message("=========================================================")

  st <- list(status = "running", started = Sys.time(), finished = NULL,
             n_done = sum(done_before), n_done_before = sum(done_before),
             n_scans = 0L, skipped = character(0), failed = list())
  volume_write_settings(cfg, st)

  # Build the job queue (event time per day)
  queue <- list()
  for (d in seq_along(todo)) {
    day    <- todo[d]
    window <- get_scan_window(day, cfg$roost_lat, cfg$roost_lon, cfg$event, cfg$start_off, cfg$end_off)
    if (is.na(window$start) || is.na(window$end)) {
      rec <- list(day = day, season = volume_season_label(day), status = paste("no", cfg$event, "time"),
                  n_files = 0L, n_scans = 0L, rows = NULL, skipped = character(0), areas = NULL,
                  attempts = 0L, finished = Sys.time())
      saveRDS(rec, volume_day_file(cfg, day))
      st$n_done <- st$n_done + 1L
      next
    }
    queue[[length(queue) + 1]] <- list(day = day, window = window, attempt = 1L, exclude = character(0))
  }

  running  <- list()
  t_session <- Sys.time(); n_session <- 0L
  while (length(queue) > 0 || length(running) > 0) {
    # Keep n_parallel workers busy
    while (length(running) < cfg$n_parallel && length(queue) > 0) {
      running[[length(running) + 1]] <- volume_start_worker(cfg, queue[[1]])
      queue[[1]] <- NULL
    }
    Sys.sleep(1)

    keep <- rep(TRUE, length(running))
    for (i in seq_along(running)) {
      w <- running[[i]]
      timed_out <- w$proc$is_alive() &&
        as.numeric(difftime(Sys.time(), w$started, units = "mins")) > cfg$timeout_min
      if (w$proc$is_alive() && !timed_out) next
      keep[i] <- FALSE
      out <- volume_finish_worker(cfg, w, timed_out)

      if (out$outcome == "done") {
        rec <- out$rec
        st$n_done  <- st$n_done + 1L
        st$n_scans <- st$n_scans + rec$n_scans
        st$skipped <- c(st$skipped, if (length(rec$skipped)) paste0(format(rec$day), ": ", rec$skipped))
        n_session  <- n_session + 1L
        left <- length(cfg$days) - st$n_done - length(st$failed)
        per_day <- as.numeric(difftime(Sys.time(), t_session, units = "hours")) / n_session
        message(sprintf("[%s] %s  %2d scans%s | %d/%d days done | %d running | about %.1f h left",
                        format(Sys.time(), "%Y-%m-%d %H:%M:%S"), format(rec$day), rec$n_scans,
                        if (rec$status == "ok") "" else paste0(" (", rec$status, ")"),
                        st$n_done, length(cfg$days), sum(keep), left * per_day))
      } else if (out$outcome == "retry") {
        message(sprintf("[%s] %s  retry %d: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                        format(w$day), out$job$attempt, out$reason))
        queue[[length(queue) + 1]] <- out$job
      } else {
        message(sprintf("[%s] %s  FAILED after %d tries: %s (log: %s)", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                        format(w$day), w$attempt, out$reason, w$log_file))
        st$failed[[format(w$day)]] <- out$reason
      }
      volume_write_settings(cfg, st)
    }
    running <- running[keep]
  }

  # Remove empty download folders
  if (!cfg$keep_pvol) unlink(file.path(cfg$data_dir, "work"), recursive = TRUE)

  # Join every saved day into the Excel file
  st$finished <- Sys.time()
  summary <- volume_merge(cfg, st)
  st$n_scans <- sum(summary$scans)                     # totals over every saved day,
  st$skipped <- attr(summary, "skipped")               # not just this session
  st$status <- if (length(st$failed) > 0) {
    sprintf("finished with %d failed day(s) - run the same command again to retry them", length(st$failed))
  } else "completed"
  volume_write_settings(cfg, st, summary)

  message("\nDone: ", st$n_done, " of ", length(cfg$days), " days, ", length(st$failed), " failed")
  message("Output:   ", normalizePath(cfg$out_file, winslash = "/"))
  message("Settings: ", normalizePath(cfg$settings_file, winslash = "/"))
  invisible(cfg$out_file)
}

# =============================================================================
# Join the saved days into one Excel workbook
# =============================================================================

volume_merge <- function(cfg, st) {
  message("\nJoining finished days into the Excel file ...")
  day_files <- volume_day_file(cfg, cfg$days)
  have      <- file.exists(day_files)
  recs      <- lapply(day_files[have], readRDS)

  seasons_all <- volume_season_label(cfg$days)
  info <- data.frame(
    season  = seasons_all,
    done    = have,
    data    = FALSE,
    scans   = 0L,
    skipped = 0L,
    stringsAsFactors = FALSE)
  info$data[have]    <- vapply(recs, function(r) r$n_scans > 0, TRUE)
  info$scans[have]   <- vapply(recs, function(r) as.integer(r$n_scans), 1L)
  info$skipped[have] <- vapply(recs, function(r) length(r$skipped), 1L)

  summary <- do.call(rbind, lapply(split(info, factor(info$season, levels = unique(seasons_all))), function(s)
    data.frame(season = s$season[1], days_in_run = nrow(s), days_with_data = sum(s$data),
               days_no_data = sum(s$done & !s$data), scans = sum(s$scans),
               scans_skipped = sum(s$skipped), days_not_finished = sum(!s$done),
               stringsAsFactors = FALSE)))
  rownames(summary) <- NULL

  rows <- lapply(recs, `[[`, "rows")
  rows <- rows[!vapply(rows, is.null, TRUE)]
  vol  <- if (length(rows) > 0) do.call(rbind, rows) else NULL
  rm(rows)
  if (!is.null(vol)) {
    vol <- vol[order(vol$scan_time_utc, match(vol$compass, COMPASS_16)), , drop = FALSE]
    vol$season <- volume_season_label(as.Date(substr(vol$event_time_utc, 1, 10)))
    rownames(vol) <- NULL
  }
  areas <- NULL
  for (r in recs) if (!is.null(r$areas)) { areas <- r$areas; break }
  skipped_all <- unlist(lapply(recs, function(r)
    if (length(r$skipped) > 0) paste0(format(r$day), ": ", r$skipped)))
  rm(recs); invisible(gc())

  header_style <- openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = "#2C3E50", halign = "CENTER",
                                        textDecoration = "bold", border = "Bottom", borderColour = "#AAAAAA")
  wb <- openxlsx::createWorkbook()

  # Volume sheet(s): split at season boundaries if over Excel's row limit
  n_vol <- if (is.null(vol)) 0L else nrow(vol)
  chunks <- list(seq_len(n_vol))
  if (n_vol > EXCEL_MAX_ROWS - 1L) {
    chunks <- list(); start <- 1L
    while (start <= n_vol) {
      end <- min(n_vol, start + EXCEL_MAX_ROWS - 2L)
      if (end < n_vol) {        # move back to the start of that season
        cut <- max(which(vol$season[start:end] != vol$season[end + 1L])) + start - 1L
        if (is.finite(cut) && cut >= start) end <- cut
      }
      chunks[[length(chunks) + 1]] <- start:end
      start <- end + 1L
    }
  }
  vol_sheets <- if (length(chunks) == 1) "Volume" else paste0("Volume ", seq_along(chunks))
  for (k in seq_along(chunks)) {
    openxlsx::addWorksheet(wb, vol_sheets[k])
    if (n_vol > 0) {
      openxlsx::writeData(wb, vol_sheets[k], vol[chunks[[k]], , drop = FALSE], headerStyle = header_style)
      openxlsx::freezePane(wb, vol_sheets[k], firstRow = TRUE)
      openxlsx::setColWidths(wb, vol_sheets[k], cols = 1:7, widths = c(24, 7, 20, 6, 30, 7, 20))
      openxlsx::setColWidths(wb, vol_sheets[k], cols = 8:(8 + cfg$n_rings + 1L), widths = 9)
    }
  }

  openxlsx::addWorksheet(wb, "Bucket Areas")
  if (!is.null(areas)) {
    openxlsx::writeData(wb, "Bucket Areas",
                        sprintf("Area covered by each compass sector and distance ring (km2). Column 1 = 0-%g km from roost, column %d = %g-%g km.",
                                cfg$ring_km, cfg$n_rings, (cfg$n_rings - 1) * cfg$ring_km, cfg$n_rings * cfg$ring_km),
                        startRow = 1, startCol = 1)
    openxlsx::writeData(wb, "Bucket Areas", data.frame(compass = COMPASS_16, round(areas, 2), check.names = FALSE),
                        startRow = 3, headerStyle = header_style)
    openxlsx::freezePane(wb, "Bucket Areas", firstActiveRow = 4, firstActiveCol = 2)
  }

  openxlsx::addWorksheet(wb, "Notes")
  openxlsx::writeData(wb, "Notes", data.frame(Notes = c(
    sprintf("Ring columns 1-%d hold summed linear reflectivity Z (mm^6/m^3) for each compass sector and %g km ring.",
            cfg$n_rings, cfg$ring_km),
    "Each pixel is converted with Z = 10^(dBZ/10) before summing, so the values are additive.",
    sprintf("Only pixels of %g dBZ and above are counted (the same echoes shown on the radar maps).", cfg$min_dbz),
    "Blank cell = no echo in that bucket. Pixels within the radar suppression zone are excluded.",
    "Bucket areas (km2) are on the Bucket Areas sheet. Days and scans per season are on the Seasons sheet.",
    "The season column (last) is the winter the scan belongs to, e.g. 1995-96 = Dec 1995 + Jan 1996.",
    if (length(vol_sheets) > 1) sprintf("Rows are split over %d Volume sheets (Excel row limit), at season boundaries.", length(vol_sheets)),
    "",
    paste("Roost preset:", cfg$preset_name, "| radar", cfg$radar_id),
    paste("Dates:", cfg$date_start, "to", cfg$date_end,
          if (!is.null(cfg$months)) paste("| months", paste(month.abb[cfg$months], collapse = ", ")),
          "|", cfg$event, cfg$start_off, "to", sprintf("%+d", as.integer(cfg$end_off)), "minutes"),
    paste("Run started:", volume_fmt_time(st$started)),
    paste("Run finished:", volume_fmt_time(st$finished)),
    if (length(st$failed) > 0) sprintf("%d day(s) failed and are missing - see the settings file.", length(st$failed)),
    paste("Full settings:", basename(cfg$settings_file)))), headerStyle = header_style)
  openxlsx::setColWidths(wb, "Notes", cols = 1, widths = 110)

  openxlsx::addWorksheet(wb, "Seasons")
  openxlsx::writeData(wb, "Seasons", summary, headerStyle = header_style)
  openxlsx::setColWidths(wb, "Seasons", cols = 1:7, widths = 16)
  openxlsx::freezePane(wb, "Seasons", firstRow = TRUE)

  tmp <- sub("\\.xlsx$", "_writing.xlsx", cfg$out_file)
  openxlsx::saveWorkbook(wb, tmp, overwrite = TRUE)
  if (file.exists(cfg$out_file)) unlink(cfg$out_file)
  file.rename(tmp, cfg$out_file)
  message("  ", n_vol, " rows written to ", basename(cfg$out_file),
          if (length(vol_sheets) > 1) paste0(" (", length(vol_sheets), " Volume sheets)"))
  attr(summary, "skipped") <- if (is.null(skipped_all)) character(0) else skipped_all
  summary
}

# Rebuild the Excel file from the saved days without processing anything
merge_volume_only <- function(preset_name, date_start, date_end) {
  cfg <- volume_run_config(preset_name, date_start, date_end)
  if (!dir.exists(cfg$parts_dir)) stop("No finished days found in ", cfg$parts_dir)
  have <- file.exists(volume_day_file(cfg, cfg$days))
  st <- list(status = sprintf("rebuilt from saved days (%d of %d days finished)", sum(have), length(cfg$days)),
             started = Sys.time(), finished = Sys.time(), n_done = sum(have), n_done_before = sum(have),
             n_scans = 0L, skipped = character(0), failed = list())
  summary <- volume_merge(cfg, st)
  st$n_scans <- sum(summary$scans)
  st$skipped <- attr(summary, "skipped")
  volume_write_settings(cfg, st, summary)
  invisible(cfg$out_file)
}
