###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the function to load the weather series.                     #
################################################################################################### 

func_load_weather <- function(run_params) {
  
  cat("  Loading daily weather...\n")
  
  filepath_weather <- file.path(normalizePath(run_params$dir_data_weather),
                                run_params$filename_weather)
  
  if (!file.exists(filepath_weather)) {
    func_customlog("File does not exist: ", filepath_weather, level = 2)
    func_stop()
  }
  
  
  tryCatch({data_raw <- read.table(filepath_weather,
                                   header = FALSE,
                                   skip = run_params$file_weather_nskip,
                                   stringsAsFactors = FALSE)},
           error = function(err) {
             func_customlog("Error reading file with daily weather: ", filepath_weather, level = 2)
             func_stop()
           })
  
  
  weather_cols <- c("year", "doy", "hour", "t2m_mean", "precip")
  if (ncol(data_raw) != 5) {
    func_customlog("File with daily weather does not have five columns. Please fix it: ", filepath_weather, level = 2)
    func_customlog("Expected columns (no titles): ", paste0(weather_cols, collapse = " | "), level = 0)
    func_stop()
  }
  names(data_raw) <- weather_cols
  
  
  # Type check of the meteo values ----------------------------------------------------------------
  t2m_bad_ids <- which(is.na(as.numeric(data_raw$t2m_mean)))
  if (length(t2m_bad_ids) > 0) {
    id_wrong_first <- t2m_bad_ids[1]
    func_customlog("There is a problem with the meteo data. ", length(t2m_bad_ids), " temperature value(s) are wrong. Please fix them and run the model again.\n The first bad value is:", level = 2)
    func_customlog(paste(data_raw[id_wrong_first,], collapse = " "))
    func_stop()
  }
  precip_bad_ids <- which(is.na(as.numeric(data_raw$precip)))
  if (length(precip_bad_ids) > 0) {
    id_wrong_first <- precip_bad_ids[1]
    func_customlog("There is a problem with the meteo data. ", length(precip_bad_ids), " precipitation values are wrong. Please fix them and run the model again.\n The first bad value is:", level = 2)
    func_customlog(paste(data_raw[id_wrong_first,], collapse = " "))
    func_stop()
  }
  

  # Values are numeric at this point (checked just above).
  data_raw$t2m_mean <- as.numeric(data_raw$t2m_mean)
  data_raw$precip   <- as.numeric(data_raw$precip)
  
  # Plausibility of the meteo values --------------------------------------------------------------
  # Missing-value codes (e.g. -999, -9999) are common in raw logger exports:
  # they are numeric, so they pass the checks above, but they produce nonsense results.
  t2m_lim    <- c(-70, 50)  # [deg C]: plausible range of daily mean air temperature.
  precip_max <- 1000        # [mm d-1]: plausible maximum of daily precipitation.
  precip_min <- -900        # [mm d-1]: values at or below this are taken as missing-value codes.
  
  t2m_bad_ids <- which((data_raw$t2m_mean < t2m_lim[1]) | (data_raw$t2m_mean > t2m_lim[2]))
  if (length(t2m_bad_ids) > 0) {
    i <- t2m_bad_ids[1]
    func_customlog("There is a problem with the meteo data: ", length(t2m_bad_ids), " temperature value(s) are outside the plausible range [",
                   t2m_lim[1], ", ", t2m_lim[2], "] \u00B0C.", level = 2)
    func_customlog("        The first one is around line ", i + run_params$file_weather_nskip, " (year ", data_raw$year[i], ", doy ", data_raw$doy[i],
                   ", value ", data_raw$t2m_mean[i], "). Is it a missing-value code? Please fix the file manually.", level = 0)
    func_stop()
  }
  
  precip_bad_ids <- which((data_raw$precip <= precip_min) | (data_raw$precip > precip_max))
  if (length(precip_bad_ids) > 0) {
    i <- precip_bad_ids[1]
    func_customlog("There is a problem with the meteo data: ", length(precip_bad_ids), " precipitation value(s) are implausible (<= ",
                   precip_min, " or > ", precip_max, " mm).", level = 2)
    func_customlog("        The first one is around line ", i + run_params$file_weather_nskip, " (year ", data_raw$year[i], ", doy ", data_raw$doy[i],
                   ", value ", data_raw$precip[i], "). Is it a missing-value code? Please fix the file manually.", level = 0)
    func_stop()
  }
  
  # Small negative precipitation values are sensor artifacts: set them to 0, with a warning.
  precip_neg_ids <- which(data_raw$precip < 0.0)
  if (length(precip_neg_ids) > 0) {
    i <- precip_neg_ids[1]
    func_customlog("The meteo data contain ", length(precip_neg_ids), " negative precipitation value(s), which will be set to 0.", level = 1)
    func_customlog("          The first one is around line ", i + run_params$file_weather_nskip, " (year ", data_raw$year[i], ", doy ", data_raw$doy[i],
                   ", value ", data_raw$precip[i], ").", level = 0)
    data_raw$precip[precip_neg_ids] <- 0.0
  }
  
  
  # Check for timestamp problems ------------------------------------------------------------------
  data_raw$timestamp <- as.Date(paste(data_raw$year, data_raw$doy), format = "%Y %j", tz = "UTC")
  
  # NA timestamp.
  i <- which(is.na(data_raw$timestamp))[1]
  if (!is.na(i)) {
    func_customlog("There is a problem with the meteo data: invalid date around line ", i + run_params$file_weather_nskip, " (year: ", data_raw$year[i], "; doy: ", data_raw$doy[i], ")", level = 2)
    func_customlog("        Please check and fix manually.", level = 0)
    func_stop()
  }
  
  
  # Non-daily increments.
  daydiff <- as.numeric(diff(data_raw$timestamp))
  i       <- which(daydiff != 1)[1]
  if (!is.na(i)) {
    func_customlog("There is a problem with the meteo data: the series is not daily between line ", i + run_params$file_weather_nskip,
                   " (year ", data_raw$year[i], ", doy ", data_raw$doy[i], ") and line ", i + 1 + run_params$file_weather_nskip,
                   " (year ", data_raw$year[i+1], ", doy ", data_raw$doy[i+1], ").", level = 2)
    if (daydiff[i] > 1) {
      func_customlog("        There are ", daydiff[i] - 1, " missing day(s). Please check and fix manually.", level = 0)
    } else {
      func_customlog("        Dates are duplicated or not in ascending order. Please check and fix manually.", level = 0)
    }
    func_stop()
  }
  
  
  data_raw$month <- as.integer(format(data_raw$timestamp, "%m"))
  
  # Hydrological year always starts 92 days before calendar year in the Northern Hemisphere,
  # 92 + 183 = 275 days before calendar year in the Southern Hemisphere.
  if (run_params$north_south == "North") {
    data_raw$year_hydro <- as.integer(format(data_raw$timestamp + 92, "%Y"))
  } else {
    data_raw$year_hydro <- as.integer(format(data_raw$timestamp + 275, "%Y"))
  }
  
  data_weather <- data_raw[, c(6, 1, 8, 7, 2, 4, 5)]
  
  return(data_weather)
  
}
