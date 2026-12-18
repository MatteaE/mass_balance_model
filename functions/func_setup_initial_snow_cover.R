###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to call the computation of the initial snow cover.  #
###################################################################################################


# The initial snow cover can be either (1) a single, constant estimated map
# (from topography, avalanches and user-defined snow line elevation)
# or (2) the result of the previous year of modeling at the starting date
# of the simulation.
# In case (2), we distinguish between initial snow cover for winter
# and for annual modeling, since the two can have different
# dates, depending on the dates of the annual and winter stakes.
# Case (2) is obviously not applicable to the first year of modeling
# (there is no previous result for it).
func_setup_initial_snow_cover <- function(year_data,
                                          year_data_prev,
                                          data_dhms,
                                          data_dems,
                                          grids_snowdist_topographic,
                                          swe_prev_available,
                                          run_params) {
  
  cat("Setting up the initial snow cover...\n")
  
  # If told to do so, use the previous year's result as starting SWE map.
  # We can do that only if the previous modeled year is also the previous
  # year (we have to save memory by keeping only the last model output!).
  use_prev_logi <- (run_params$initial_snow_dist_from_model) &&
    (swe_prev_available[year_data$year_id])  &&
    (year_data_prev$year_cur == year_data$year_cur - 1)
  
  if (use_prev_logi) {
    
    # NOTE: we retrieve the weather_series_annual_cur
    # and mod_output_annual_cur of the PREVIOUS year!
    # The previous year's vec_swe_all holds n+1 SWE maps (n = number of simulated days):
    # map k (k = 1..n) is the SWE at 00:00 of timestamp[k], and map n+1 is the SWE
    # at the end of the last simulated day (00:00 of timestamp[n] + 1).
    # dates_prev holds the date (at 00:00) of each of the n+1 maps.
    ts_prev                <- year_data_prev$weather_series_annual_cur$timestamp
    dates_prev             <- c(ts_prev, ts_prev[length(ts_prev)] + 1)
    swe_prev_annual_map_id <- match(year_data$model_time_bounds[1], dates_prev)
    swe_prev_winter_map_id <- NA_integer_
    if (year_data$process_winter) {
      swe_prev_winter_map_id <- match(year_data$model_time_bounds[3], dates_prev)
    }
    
    # Should never happen (the current simulation always starts within or
    # right after the previous one), but fall back safely if it does.
    if (is.na(swe_prev_annual_map_id) || (year_data$process_winter && is.na(swe_prev_winter_map_id))) {
      func_customlog("Year ", year_data$year_cur, ": the start of the current simulation is not covered by the simulation of the previous year.", level = 1)
      func_customlog("          Initial SWE will be estimated from the given parameters instead.", level = 0)
      use_prev_logi <- FALSE
    }
  }
  
  if (use_prev_logi) {
    
    cat("Initial SWE set from model result of the previous year.\n")
    
    year_data$snowdist_init_annual <- setValues(data_dhms$elevation[[year_data$dhm_grid_id]],
                                                year_data_prev$mod_output_annual_cur$vec_swe_all[(swe_prev_annual_map_id - 1) * run_params$grid_ncells + 1:run_params$grid_ncells])
    if (year_data$process_winter) {
      year_data$snowdist_init_winter <- setValues(data_dhms$elevation[[year_data$dhm_grid_id]],
                                                  year_data_prev$mod_output_annual_cur$vec_swe_all[(swe_prev_winter_map_id - 1) * run_params$grid_ncells + 1:run_params$grid_ncells])
    }
    
    # Here instead estimate the initial snow cover from snow line elevation,
    # topography, avalanches and snow probes if available.
  } else {
    
    cat("Initial SWE estimated from given parameters.\n")
    
    year_data$snowdist_init_annual <- func_compute_initial_snow_cover(run_params,
                                                                      data_dhms,
                                                                      data_dems,
                                                                      grids_snowdist_topographic,
                                                                      year_data$grids_avalanche_cur,
                                                                      year_data$dist_probes_norm_values_red,
                                                                      year_data$dhm_grid_id,
                                                                      year_data$dem_grid_id)
    year_data$snowdist_init_winter <- year_data$snowdist_init_annual
  }
  
  return(year_data)
  
}
