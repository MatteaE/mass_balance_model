###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the routine to determine the modeling periods, both for      #
#                 the winter period and the annual model.                                         #
################################################################################################### 

# The output is a vector of four Date objects: start and end of the annual
# modeling period, and same for the winter modeling period.

# ANNUAL modeling period starts at the beginning of the observation
# period with the earliest start (i.e. the stake which was surveyed first
# on the previous year), but no later than the start of the hydrological year
# (Oct 1 YYYY-1, or Apr 1 YYYY-1 in the Southern Hemisphere). It also includes
# the start of the winter measurements and of the fixed winter period.
# Annual modeling period ends at the end of the observation period with the latest end
# (i.e. the annual stake which was surveyed last on the current year), but no earlier than
# the end of the hydrological year and of the end of the fixed winter period.
# Note: annual modeling period also includes the full winter modeling period, since there are plots
# detailing the winter stakes within the final (i.e., annual) simulation.
# WINTER modeling period starts at the beginning of the observation period with the earliest start
# (among the winter ones), but no later than the start of the hydrological year,
# so that there can be enough snowfall to have a proper snowpack (thus, realistic avalanches) even if
# the winter measurements would start later (e.g. in case they are set to NA
# and the mass balance minimum occurs late).
# Winter modeling period ends on the end day of the measurement
# with the latest end (among the winter ones).
func_compute_modeling_periods <- function(year_data, run_params, year_cur_params) {
  
  # na.rm because we also support NA as start date, meaning
  # "end of previous ablation season" i.e. mass balance minimum.
  # NOTE: we don't change the modeling period to include stakes
  # which start at NA. So if the mass balance minimum happens
  # before the start of the simulation and there isn't a measurement
  # before that date, the starting date of those stakes will be
  # set at the start of the simulation.
  # We use year_cur_params$hydro_end-1 since hydro_end is Oct 1 (00:00, i.e. as.Date(Oct 1)),
  # which means we can stop modeling after the (weather series) time step of Sep 30.
  # Same logic in the Southern Hemisphere (but with Apr 1 / Mar 31 instead of Oct 1 / Sep 30).
  annual_start <- min(c(year_cur_params$hydro_start, year_data$massbal_annual_meas_cur$start_date, year_data$massbal_winter_meas_cur$start_date, year_cur_params$fixed_winter_start), na.rm = T)
  annual_end   <- max(c(year_cur_params$hydro_end-1, year_data$massbal_annual_meas_cur$end_date, year_cur_params$fixed_winter_end))
  
  winter_start <- NA
  winter_end   <- NA
  if (year_data$process_winter) {
    winter_start <- min(c(year_cur_params$hydro_start, year_data$massbal_winter_meas_cur$start_date), na.rm = T)
    winter_end   <- max(year_data$massbal_winter_meas_cur$end_date)
  }
  
  year_data$model_time_bounds <- c(annual_start, annual_end, winter_start, winter_end)
  return(year_data)
  
}
