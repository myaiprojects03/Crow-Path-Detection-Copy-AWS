# =============================================================================
# volume_grid.R — Sum linear reflectivity Z (mm^6/m^3) by compass sector and
# distance ring around the roost, for one radar scan.
#
# Used by the Roost Volume run (volume_main.R). Defines functions only; uses
# helpers from modules/utils/utils.R and modules/io/io.R.
# =============================================================================

COMPASS_16 <- c("N", "NNE", "NE", "ENE", "E", "ESE", "SE", "SSE",
                "S", "SSW", "SW", "WSW", "W", "WNW", "NW", "NNW")

# Sector index 1..16 for a bearing in degrees (N centred on 0°, 22.5° wide)
bearing_to_sector16 <- function(bearing_deg) {
  as.integer(floor(((bearing_deg + 11.25) %% 360) / 22.5)) + 1L
}

# Ring index 1..n_rings for a distance in km (ring k covers (k-1, k] km)
distance_to_ring <- function(dist_km, ring_km = 1) {
  as.integer(pmax(1L, ceiling(dist_km / ring_km)))
}

# Read one pvol file and return a flat data frame of PPI pixels (lon, lat, DBZH)
# out to range_max_m from the radar. Mirrors process_scan_file() in io.R but
# with a wider range, because the far rings around the roost lie up to ~72 km
# from the radar (e.g. ~72 km from KLWX for Montrose).
# range_max_m = NULL: work it out from the radar position, so the projection
# reaches reach_km + 2 km beyond the roost in every direction.
read_scan_pixels <- function(file_path, elevation_deg, range_max_m, grid_size_m,
                             roost_lat = NULL, roost_lon = NULL, reach_km = 40) {
  # On a read error, retry with the fallback station list, then always switch
  # back to the main list (data/locations.dat, which has the TDWR sites).
  # Otherwise one bad file would leave TIAD/TDCA unreadable for the rest of the run.
  pvol <- tryCatch(bioRad::read_pvolfile(file_path), error = function(e) {
    if (exists("CUSTOM_STATION_FILE_FALLBACK")) {
      load_station_file_if_available(CUSTOM_STATION_FILE_FALLBACK, quiet = TRUE)
    }
    on.exit(if (exists("CUSTOM_STATION_FILE"))
      load_station_file_if_available(CUSTOM_STATION_FILE, quiet = TRUE), add = TRUE)
    bioRad::read_pvolfile(file_path)
  })
  scan <- bioRad::get_scan(pvol, elevation_deg)
  if (is.null(range_max_m)) {
    d_km <- vectorized_distance_km(roost_lat, roost_lon, pvol$geo$lat, pvol$geo$lon)
    range_max_m <- ceiling(d_km + reach_km + 2) * 1000
  }
  ppi  <- bioRad::project_as_ppi(scan, grid_size = grid_size_m, range_max = range_max_m)

  df <- ppi_to_df(ppi, params = "DBZH")
  # VCP is stored in the pvol attributes (how/vcp) for NEXRAD files
  vcp <- tryCatch({
    v <- pvol$attributes$how$vcp
    if (!is.null(v) && length(v) == 1 && !is.na(v)) as.character(v) else "unknown"
  }, error = function(e) "unknown")

  list(
    df        = df,
    ppi       = ppi,
    scan_time = as.POSIXct(scan$datetime, tz = "UTC"),
    radar_lat = pvol$geo$lat,
    radar_lon = pvol$geo$lon,
    vcp       = vcp
  )
}

# Core: build the sector x ring grid for one scan.
#
# Returns a list with:
#   sum_z     16 x n_rings matrix of summed linear Z = 10^(dBZ/10), mm^6/m^3 (NA = no echo)
#   n_valid     16 x n_rings matrix of pixels with a finite dBZ value
#   area_km2    16 x n_rings matrix of area covered (pixels outside the radar
#               suppression zone x pixel area)
#   pixels      the pixel table with sector / ring columns, for checks
#   min_dbz     only pixels at or above this value are summed (same cut-off as
#               the main map's MAP_DBZH_TRANSPARENT_BELOW). NA = sum all values.
compute_volume_grid <- function(px_df, roost_lat, roost_lon, radar_lat, radar_lon,
                                n_rings = 40L, ring_km = 1, grid_size_m = 500,
                                radar_suppress_km = 0, min_dbz = NA_real_) {

  px_df$dist_km    <- vectorized_distance_km(roost_lat, roost_lon, px_df$lat, px_df$lon)
  px_df$bearing    <- vectorized_bearing_deg(roost_lat, roost_lon, px_df$lat, px_df$lon)
  px_df$dist_radar <- vectorized_distance_km(radar_lat, radar_lon, px_df$lat, px_df$lon)

  px_df <- px_df[px_df$dist_km > 0 & px_df$dist_km <= n_rings * ring_km, , drop = FALSE]
  px_df$sector     <- bearing_to_sector16(px_df$bearing)
  px_df$ring       <- distance_to_ring(px_df$dist_km, ring_km)
  px_df$suppressed <- px_df$dist_radar < radar_suppress_km
  px_df$echo       <- is.finite(px_df$DBZH) & !px_df$suppressed    # any echo (used for weather flag)
  px_df$valid      <- px_df$echo                                   # pixels that go into the sums
  if (!is.na(min_dbz)) px_df$valid <- px_df$valid & px_df$DBZH >= min_dbz

  sectors <- factor(px_df$sector, levels = 1:16)
  rings   <- factor(px_df$ring,   levels = seq_len(n_rings))

  # Sum linear reflectivity Z (mm^6/m^3), not dBZ: Z = 10^(dBZ/10) is additive
  z_valid   <- ifelse(px_df$valid, 10^(px_df$DBZH / 10), 0)
  sum_z   <- tapply(z_valid,                list(sectors, rings), sum)
  n_valid   <- tapply(as.integer(px_df$valid), list(sectors, rings), sum)
  n_cover   <- tapply(as.integer(!px_df$suppressed), list(sectors, rings), sum)

  sum_z[is.na(sum_z)] <- 0
  n_valid[is.na(n_valid)] <- 0L
  n_cover[is.na(n_cover)] <- 0L
  sum_z[n_valid == 0]   <- NA_real_   # no echo in bucket -> blank

  pixel_area_km2 <- (grid_size_m / 1000)^2
  dimnames_out <- list(COMPASS_16, as.character(seq_len(n_rings)))
  dimnames(sum_z) <- dimnames(n_valid) <- dimnames(n_cover) <- dimnames_out

  list(
    sum_z  = sum_z,
    n_valid  = n_valid,
    area_km2 = n_cover * pixel_area_km2,
    pixels   = px_df
  )
}

# Weather flag, same rule as the main pipeline (pipeline.R, step B2):
# share of echo pixels 1-30 km from the roost that are >= 10 dBZ; above 30%
# the scan is flagged "weather_skip (x% coverage)", otherwise "clear".
weather_flag_for_scan <- function(px_df,
                                  min_km = DETECTION_MIN_DIST_KM, max_km = DETECTION_MAX_DIST_KM,
                                  dbz_min = WEATHER_COVERAGE_DBZH_MIN,
                                  max_cov = MAX_ANNULUS_WEATHER_COVERAGE) {
  ann <- px_df[px_df$echo & px_df$dist_km >= min_km & px_df$dist_km <= max_km, , drop = FALSE]
  coverage <- if (nrow(ann) > 0) mean(ann$DBZH >= dbz_min) else 0
  flag <- if (coverage > max_cov) paste0("weather_skip (", round(coverage * 100, 1), "% coverage)") else "clear"
  list(flag = flag, coverage = coverage)
}

# Geometric area of each sector/ring bucket (km2), for checking the pixel-based areas
geometric_bucket_area_km2 <- function(n_rings = 40L, ring_km = 1) {
  r2 <- seq_len(n_rings) * ring_km
  r1 <- r2 - ring_km
  pi * (r2^2 - r1^2) / 16
}
