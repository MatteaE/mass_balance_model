###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to extract and organize the overview values for     #
#                 the year, for the final overview plots.                                         #
###################################################################################################


func_save_overview_values <- function(year_data,
                                      year_cur_params,
                                      run_params,
                                      df_overview) {
  
  # Save overview values for the year.
  # After the loop we show them in the multi-year plots.
  df_overview$mb_annual_hydro[year_data$year_id]      <- year_data$massbal_annual_values[["hydro.mean"]] * run_params$output_mult / 1e3
  df_overview$mb_winter_fixed[year_data$year_id]      <- year_data$massbal_winter_values[["fixed.mean"]] * run_params$output_mult / 1e3
  df_overview$ela[year_data$year_id]                  <- year_data$ela_aar[["ela"]]
  df_overview$aar[year_data$year_id]                  <- year_data$ela_aar[["aar"]] * 100
  df_overview$snowcover_days_min[year_data$year_id]   <- year_data$snowcover_min
  df_overview$snowcover_days_mean[year_data$year_id]  <- year_data$snowcover_mean
  df_overview$melt_factor[year_data$year_id]          <- year_cur_params$melt_factor + year_data$optim_corr_annual$melt_factor
  df_overview$rad_fact_ice[year_data$year_id]         <- year_cur_params$rad_fact_ice + year_data$optim_corr_annual$rad_fact_ice
  df_overview$rad_fact_snow[year_data$year_id]        <- year_cur_params$rad_fact_snow + year_data$optim_corr_annual$rad_fact_ice * year_cur_params$rad_fact_ratio_snow_ice
  df_overview$prec_corr[year_data$year_id]            <- year_cur_params$prec_corr + year_data$optim_corr_annual$prec_corr
  df_overview$mb_range[year_data$year_id]             <- diff(range(year_data$mod_output_annual_cur$gl_massbal_cumul[year_data$id_hydro_start:year_data$id_hydro_end])) * run_params$output_mult / 1e3
  df_overview$pdd_sum_hydro_aws[year_data$year_id]    <- year_data$pdd_sum_hydro
  df_overview$abl_grad_mod[year_data$year_id]         <- year_data$abl_grad_mod
  
  # Below: additional output values in case the year has measured mass balance data.
  if (year_data$nstakes_annual > 0) {
    
    df_overview$mb_annual_meas_corr[year_data$year_id]  <- year_data$massbal_annual_values[["meas_period_corr.mean"]] * run_params$output_mult / 1e3
    df_overview$mb_annual_meas[year_data$year_id]       <- year_data$massbal_annual_values[["meas_period.mean"]] * run_params$output_mult / 1e3

    df_overview$rmse[year_data$year_id]                 <- year_data$mod_output_annual_cur$weighted_rms * run_params$output_mult / 1e3
    df_overview$rmse_unweighted[year_data$year_id]      <- year_data$mod_output_annual_cur$global_rms * run_params$output_mult / 1e3
    
    df_overview$abl_grad_meas[year_data$year_id]        <- year_data$abl_grad_meas
    df_overview$year_has_annual_data[year_data$year_id] <- TRUE
    
  }
  
  
  if (year_data$process_winter) {
    df_overview$mb_winter_meas[year_data$year_id]         <- year_data$massbal_winter_values[["meas_period.mean"]] * run_params$output_mult / 1e3
    df_overview$winter_rmse[year_data$year_id]            <- year_data$mod_output_annual_cur$weighted_rms_winter * run_params$output_mult / 1e3
    df_overview$winter_rmse_unweighted[year_data$year_id] <- year_data$mod_output_annual_cur$global_rms_winter * run_params$output_mult / 1e3
    df_overview$year_process_winter[year_data$year_id]    <- TRUE
  }
  
  if (year_data$run_loo_logi) {
    df_overview$loo_rmse[year_data$year_id]               <- year_data$weighted_loo_rms * run_params$output_mult / 1e3
    df_overview$loo_rmse_unweighted[year_data$year_id]    <- year_data$global_loo_rms * run_params$output_mult / 1e3
  }
  
  return(df_overview)
}
