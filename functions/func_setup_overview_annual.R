###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to prepare overview (i.e. 1-value-per-year)         #
#                 variables before the main loop.                                                 #
###################################################################################################

func_setup_overview_annual <- function(run_params) {
  
  # Here we put:
  # - the summary_df with annual summary values
  # - the areaplots_list with the annual area plots to be put in the overview_areaplot.pdf
  # - the daily_data_list with the daily glacier-wide values, used for the last overview plot.
  overview_annual <- list()

  # In this data frame we put all the annual results
  # for the overview document: glacier-wide mass balance
  # (annual and winter, all versions), ELA, AAR, RMSE,
  # optimized parameters, cumulative mass balance.
  # We also put some logical variables (one value per year)
  # such as whether the year has data and whether we already
  # computed the starting SWE (from the previous year's modeling).
  overview_annual$summary_df <- data.frame(year                        = run_params$years,
                                           pdd_sum_hydro_aws           = NA_real_, # PDD sum at the AWS over the hydrological year
                                           mb_annual_meas_corr         = NA_real_,
                                           mb_annual_meas              = NA_real_,
                                           mb_annual_hydro             = NA_real_,
                                           mb_winter_meas              = NA_real_, # This stays NA unless winter measurements are available.
                                           mb_winter_fixed             = NA_real_,
                                           ela                         = NA_real_,
                                           aar                         = NA_real_,
                                           snowcover_days_min          = NA_real_, # Minimum duration of snow cover on glacier
                                           snowcover_days_mean         = NA_real_, # Mean duration of snow cover on glacier
                                           rmse                        = NA_real_, # This is the weighted one if weights are not uniform
                                           loo_rmse                    = NA_real_, # This is the weighted one if weights are not uniform
                                           rmse_unweighted             = NA_real_, # This is always the unweighted one
                                           loo_rmse_unweighted         = NA_real_, # This is always the unweighted one
                                           winter_rmse                 = NA_real_, # This is the weighted one if weights are not uniform
                                           winter_rmse_unweighted      = NA_real_, # This is always the unweighted one
                                           melt_factor                 = NA_real_,
                                           rad_fact_ice                = NA_real_,
                                           rad_fact_snow               = NA_real_,
                                           prec_corr                   = NA_real_,
                                           mb_cumul                    = NA_real_,
                                           mb_range                    = NA_real_, # Range of the cumulative mass balance during the respective hydrological year
                                           abl_grad_meas               = NA_real_, # Measured ablation gradient, as plotted
                                           abl_grad_mod                = NA_real_, # Modeled ablation gradient, as plotted (final optimized annual simulation)
                                           year_has_annual_data        = FALSE, # If TRUE, it means we have run the annual optimization and there is an "annual measurement period"
                                           year_process_winter         = FALSE, # If TRUE, it means we have run the winter optimization and there is a "winter measurement period"
                                           year_starting_swe_available = FALSE) # This is used to optionally enable re-using of the modeled SWE as starting condition for a modeled year. If swe_prev_available[year_id] is TRUE, then year_id can use as starting condition the model output of (year_id-1).
  
  # Here we will put daily data for the overview plot
  # of cumulative daily glacierwide mass balance.
  overview_annual$daily_data_list <- list()
  

  return(overview_annual)
}
