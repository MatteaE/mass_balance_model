###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the routine to run the mass balance model over a period      #
#                 (winter or year).                                                               #
###################################################################################################

# NOTE: this R implementation is actually quite fast.
# The C++ implementation (under directory old/) is
# slower, so we keep this one.

# year_cur_params include the melt/accumulation model parameters which we will optimize!
# (For the first iteration we take the ones loaded from file).
func_massbal_model <- function(run_params,
                               year_cur_params,
                               dhm_values,
                               glacier_cell_ids,
                               surftype_init_values,
                               snowdist_init_values,
                               radiation_values_list,
                               weather_series_cur,
                               snowdist_topographic_values_red,
                               snowdist_probes_norm_values_red,
                               grids_avalanche_cur,
                               grid_ice_albedo_fact_cur_values,
                               verbose_level = 1) {
  
  
  # verbose_level = 0 is fully quiet
  # verbose_level = 1 is normal output (currently only announcing firnification-related news)
  # verbose_level = 2 is verbose (also announcing avalanches)
  
  # time_v <- as.POSIXct(rep(NA_real_, 3))
  # time_v[1] <- Sys.time()
  
  # Compute here because the snow and ice factors are subject
  # to optimization, this always stays in the middle of them.
  year_cur_params$rad_fact_firn <- (year_cur_params$rad_fact_ice + year_cur_params$rad_fact_snow) / 2 # As per IDL implementation.
  
  
  # This should be equal to the length of the selected weather series!
  # model_days_n <- as.integer(difftime(model_time_bounds[2], model_time_bounds[1], "days"))
  model_days_n <- nrow(weather_series_cur)
  
  
  # Select the correct date range for the data.frame with the daily-interpolated parameters:
  # prec_summer_fact, prec_elegrad, and temp_elegrad.
  # params_daily_df_sel is temporally aligned with weather_series_cur.
  id_summer_fact_bounds <- match(weather_series_cur$timestamp[c(1, nrow(weather_series_cur))], year_cur_params$params_daily_df$date)
  params_daily_df_sel   <- year_cur_params$params_daily_df[id_summer_fact_bounds[1]:id_summer_fact_bounds[2],]
  
  #### CORRECT PRECIPITATION UNDERCATCH ####
  # Correct precipitation undercatch with given parameters
  # (lower correction in summer).
  # We have to do it here since the correction factor
  # is subject to optimization!
  # A prec_corr = 100 means no correction (100 % of the original precipitation.)
  
  # Multiplier is the combination of precipitation correction and summer factor.
  weather_series_cur$precip_mult <- (year_cur_params$prec_corr / 100.) * params_daily_df_sel$prec_summer_fact
  
  # Final precipitation series.
  weather_series_cur$precip_corr <- weather_series_cur$precip * weather_series_cur$precip_mult
  
  
  
  #### CREATE OUTPUT VECTORS ####
  # vec_items_n is the length of each full-data modeled vector.
  # NOTE: modeled vectors have one timestep more than weather vectors because
  # they also store the initial timestep.
  # We store each daily map in
  # (nrow * ncol) components of the vector, going sequentially.
  # The first stored map holds the initial conditions (before the first day),
  # the last holds the final conditions (after the last day).
  # The vector element at index (2*nrow*ncol) + (ncol + 1) is then
  # the first (leftmost) cell of the second row, after the second day
  # of melt and accumulation.
  # (For avalanches) C++ indices start at 0 instead of 1!
  vec_items_n <- run_params$grid_ncol * run_params$grid_nrow * (model_days_n + 1)
  
  # The first three vectors will hold all the output of the mass balance model.
  vec_snow_swe      <- rep(NA_real_, vec_items_n)
  vec_surf_type     <- rep(NA_real_, vec_items_n) # We use 0 for ice, 1 for firn, 2 for snow, 4 for rock, 5 for debris.
  vec_massbal_cumul <- rep(NA_real_, vec_items_n)
  melt_cur          <- rep(NA_real_, run_params$grid_ncells) # This instead holds only a single timestep. Here goes the daily melt amount.
  gl_massbal_cumul  <- rep(0.0, model_days_n + 1)   # This holds the cumulative glacier-wide mass balance *AT THE BEGINNING* of the corresponding day (i.e. before adding the day's melt and accumulation and avalanches).
  gl_melt_daily     <- rep(0.0, model_days_n + 1)   # This holds the daily mean melt amount over the glacier *OVER* the corresponding day.
  gl_accum_daily    <- rep(0.0, model_days_n + 1)   # This holds the daily mean accumulation amount over the glacier *OVER* the corresponding day.
  gl_rainfall_daily <- rep(0.0, model_days_n + 1)   # This holds the daily mean rainfall amount over the glacier *OVER* the corresponding day.
  
  # Fill vectors with initial conditions.
  vec_snow_swe[1:run_params$grid_ncells]  <- snowdist_init_values
  vec_surf_type[1:run_params$grid_ncells] <- surftype_init_values
  vec_surf_type[which(vec_snow_swe[1:run_params$grid_ncells] > 0)] <- 2  # Add computed snow to the initial ice/firn/debris map.
  vec_massbal_cumul[1:run_params$grid_ncells] <- 0
  
  
  # This below is a vector[ncells] to keep track of the swe
  # after the last avalanche: we assume that snow can be
  # avalanched only once, so the input grid to the avalanche
  # model will be the difference between the current swe
  # and the latest swe_post_previous_avalanche (clamped to
  # positive values in case of significant melt).
  swe_post_previous_avalanche <- snowdist_init_values
  
  # This one is a vector to keep track of the total first-order net effect of avalanche redistribution.
  # It gets updated at every avalanche.
  avalanche_cumul_effect <- rep(0.0, run_params$grid_ncells)
  
  # . Precompute some vectorized variables for performance ----------------------------------------
  avalanche_day_logi       <- format(weather_series_cur$timestamp, "%m/%d") %in% run_params$model_avalanche_dates
  
  # This can have length zero (highly unlikely, possible only in a winter simulation with
  # end_date very early in the season - before the firnification date which is 1 March in the Northern Hemisphere),
  # length one (usual case), or length > 1 (rare, in case of multi-year annual stakes).
  firnification_day_logi   <- format(weather_series_cur$timestamp, "%m/%d") == run_params$firnification_date
  
  # Extracting from the data frames first saves some access time.
  t2m_mean_vec             <- weather_series_cur$t2m_mean
  precip_corr_vec          <- weather_series_cur$precip_corr
  doy_vec                  <- weather_series_cur$doy
  temp_elegrad_vec         <- params_daily_df_sel$temp_elegrad
  prec_elegrad_vec         <- params_daily_df_sel$prec_elegrad
  
  prec_elegrid_thresholded <- pmin(run_params$weather_max_precip_ele, dhm_values) - run_params$weather_aws_elevation
  temp_elegrid             <- (dhm_values - run_params$weather_aws_elevation) / 100
  
  snowdist_combined        <- snowdist_probes_norm_values_red * snowdist_topographic_values_red
  
  
  
  #### MAIN SIMULATION LOOP ####
  # time_v[2] <- Sys.time()
  for (day_id in 1:model_days_n) {
    
    # cat("\r", day_id, "/", model_days_n)
    
    #### .  COMPUTE GRIDDED WEATHER OF THE DAY ####
    # Temperature in °C, snowfall in mm w.e.
    temp_cur            <- t2m_mean_vec[day_id] + temp_elegrad_vec[day_id] * temp_elegrid
    solid_prec_frac_cur <- clamp(((1 + run_params$weather_snowfall_temp) - temp_cur) / 2, 0, 1)
    precip_cur          <- snowdist_combined * precip_corr_vec[day_id] * pmax((1 + prec_elegrid_thresholded * prec_elegrad_vec[day_id] / 1e4 ), 0.0) # 1e4: gradient is in [% / 100 m], we want [fraction / m]. The pmax() is there because precipitation should not be allowed to go below 0 if the AWS is higher than the glacier.
    accumulation_cur    <- precip_cur * solid_prec_frac_cur
    # We assume that the spatial distribution of rainfall
    # is the same as the distribution of snowfall.
    # That is, we assume that the snowdist (from probes and topographic grids)
    # controls the distribution of *total* precipitation,
    # which then is split into a solid and a liquid part
    # for each cell.
    rainfall_cur        <- precip_cur - accumulation_cur
    
    #### .  SETUP INDICES ####
    doy <- doy_vec[day_id]
    
    radiation_cur <- radiation_values_list[[doy]]
    
    offset_cur <- day_id * run_params$grid_ncells # The _cur start at the end of the first day (i.e. there is one "iteration" before which holds the initial state).
    cells_cur  <- offset_cur + 1:run_params$grid_ncells # Indices of all the grid cells with values at the end of the current day.
    cells_prev <- cells_cur - run_params$grid_ncells    # Indices of all the grid cells with values at the beginning of the current day.
    
    
    # Extract previous daily status, for faster processing.
    # Note: compared to working on vec_snow_swe[cells_prev] all the time,
    # this means that the SWE change after avalanches is not attributed to the cells_prev.
    # This new version is actually more correct (SWE of avalanches was made earlier by one day
    # when working on vec_snow_swe).
    snow_swe_prev      <- vec_snow_swe[cells_prev]
    surf_type_prev     <- vec_surf_type[cells_prev]
    massbal_cumul_prev <- vec_massbal_cumul[cells_prev]
    
    #### .  AVALANCHE ROUTINE ####
    # If we are to have an avalanche today, make it so
    # (first thing of the day, before melt and accumulation).
    # Algorithm:
    # compute grid of swe contributing to avalanche, as difference between current swe and last post-avalanche swe, clamped to positives
    # run avalanche on it
    # compute the new swe (sum of avalanche deposit and previous non-avalanched mass)
    # update cumulative mass balance, swe, surface type
    # NOTE: we update the _prev status vectors, since those are used as input to the melt model just below.
    # However, at the end of the iteration we paste the _cur status vectors within the large full-year vectors,
    # so the accounting is correct.
    if (avalanche_day_logi[day_id]) {
      
      if (verbose_level >= 2) {
        cat("Avalanche on", format(weather_series_cur$timestamp[day_id], "%Y/%m/%d"), "\n")
      }
      
      avalanche_input_values        <- pmax(0.0, snow_swe_prev - swe_post_previous_avalanche)
      avalanche_output              <- func_avalanche(run_params,
                                                      grids_avalanche_cur,
                                                      avalanche_input_values,
                                                      deposition_max_multiplier = 1.0,
                                                      preserve_edges = TRUE)
      
      # Store net avalanche effect
      avalanche_cumul_effect <- avalanche_cumul_effect + (avalanche_output - avalanche_input_values)
      
      # Update to current avalanche result.
      swe_post_previous_avalanche   <- avalanche_output + (snow_swe_prev - avalanche_input_values)
      
      massbal_cumul_prev     <- massbal_cumul_prev + swe_post_previous_avalanche - snow_swe_prev
      gl_accum_daily[day_id] <- gl_accum_daily[day_id] + mean(swe_post_previous_avalanche[glacier_cell_ids] - snow_swe_prev[glacier_cell_ids]) # Update accumulation after avalanche.
      
      # Update - previous SWE becomes the one after the avalanche at the start of the day.
      snow_swe_prev                  <- swe_post_previous_avalanche
      
      ids_snow_logi                  <- snow_swe_prev > 0
      surf_type_prev[ids_snow_logi]  <- 2
      surf_type_prev[!ids_snow_logi] <- surftype_init_values[!ids_snow_logi]
    }
    
    
    #### .  MELT MODEL ####
    # Set the entire melt_cur to 0.0 before computing values.
    melt_cur[1:run_params$grid_ncells] <- 0.0
    # Melt ice, firn and debris-covered cells.
    # We take the surf type from the previous
    # timestep to find out which cells to consider.
    # The result is a vector of cell indices
    # directly applicable to the melt_cur vector
    # (i.e. indices starting at 1).
    cells_ice      <- which(surf_type_prev == 0)
    cells_firn     <- which(surf_type_prev == 1)
    cells_snow     <- which(surf_type_prev == 2)
    cells_debris   <- which(surf_type_prev == 5)
    
    
    # Compute melt amounts.
    melt_cur[cells_ice]    <- (year_cur_params$melt_factor + 24 * year_cur_params$rad_fact_ice * grid_ice_albedo_fact_cur_values[cells_ice] / 1000. * radiation_cur[cells_ice]) * temp_cur[cells_ice]
    melt_cur[cells_firn]   <- (year_cur_params$melt_factor + 24 * year_cur_params$rad_fact_firn / 1000. * radiation_cur[cells_firn]) * temp_cur[cells_firn]
    melt_cur[cells_snow]   <- (year_cur_params$melt_factor + 24 * year_cur_params$rad_fact_snow / 1000. * radiation_cur[cells_snow]) * temp_cur[cells_snow]
    melt_cur[cells_debris] <- run_params$debris_red_fac * (year_cur_params$melt_factor + 24  * year_cur_params$rad_fact_ice / 1000. * radiation_cur[cells_debris]) * temp_cur[cells_debris]
    
    melt_cur <- pmax(0.0, melt_cur)  # Clamp to positive values: negative PDDs do not add mass.
    
    
    # Check which cells have had their snow cover depleted
    # at the current time step, to change their surface type.
    # NOTE: the "mixed" melting regime (on days where snow cover
    # gets depleted, thus having partly snow and partly ice) is ignored
    # (radiation factor should in principle be partly snow, partly ice or firn or debris).
    ids_swe_depleted         <- which(melt_cur[cells_snow] >= snow_swe_prev[cells_snow])
    snow_swe_cur             <- pmax(0, snow_swe_prev - melt_cur)
    surf_type_cur            <- surf_type_prev
    surf_type_cur[cells_snow][ids_swe_depleted] <- surftype_init_values[cells_snow][ids_swe_depleted]
    
    
    
    #### .  ACCUMULATION and MASS BALANCE ####
    # Add accumulation and update cumulative mass balance.
    snow_swe_cur                 <- snow_swe_cur + accumulation_cur
    massbal_cumul_cur            <- massbal_cumul_prev - melt_cur + accumulation_cur
    surf_type_cur[accumulation_cur > 0.0] <- 2
    gl_massbal_cumul[day_id + 1] <- mean(massbal_cumul_cur[glacier_cell_ids])
    gl_melt_daily[day_id]        <- mean(melt_cur[glacier_cell_ids])
    gl_accum_daily[day_id]       <- gl_accum_daily[day_id] + mean(accumulation_cur[glacier_cell_ids]) # We use the sum because we may already have a non-zero value here in case there has been an avalanche.
    gl_rainfall_daily[day_id]    <- mean(rainfall_cur[glacier_cell_ids])
    
    
    
    #### . TRANSFORM OLD SNOW INTO FIRN (JUST ONCE PER YEAR) -----------------------------------------
    # This is relevant especially for multi-year simulations when the 
    # initial snow distribution is taken from the model of the previous year.
    # In that case, snow from previous years must be removed from the SWE,
    # otherwise in accumulation areas we will form a thick multiannual snowpack which later will
    # never be depleted even in more negative years, leading to wrong surface type and SCAF.
    # In reality, that snow becomes firn and eventually ice.
    # Thus, in the middle of winter (1 Mar in the Northern hemisphere),
    # we subtract from the SWE distribution the old snow which turns into firn.
    # That snow is just the minimum value of SWE for each cell (minimum between the simulation
    # start and the firnification date; in general this minimum happens at a different
    # date for each cell).
    # Minimum SWE is exactly the leftover snow from the previous winter.
    # We do this close to the expected mass balance maximum because we want to have some new (current winter's) snow
    # everywhere, to not impact the surface type (snow becoming firn happens below the snowpack).
    # Since we subtract the minimum SWE, there is no risk of sending SWE into the negatives,
    # but we still check whether we are removing all the SWE of a cell; in this case,
    # we update the surface type and issue a warning.
    # This SWE subtraction does not directly count towards mass balance, but affects it a bit
    # through albedo feedback, as the removed SWE means the surface type will change sooner to ice
    # than if we had just left snow everywhere. Reality lies in between (firn albedo depends on its
    # age, but we do not simulate this).
    # For consistency, we remove initial SWE in any case, not only when
    # the initial snow distribution is taken from the previous year's model.
    # NOTE: this SWE removal does NOT modify the base grid of surface type, which is static.
    #       Thus, SWE lost to firn does not actually become "firn" in the model. For that, we would
    #       need to keep track of annual firn thickness, which is not done.
    # NOTE2: this means that total SWE (and specifically SWE in the accumulation area) has
    #        a jump on the firnification date. We have to live with it.
    # NOTE3: when there are multi-annual stakes, the firnification date
    #        happens more than once (in successive years). Thus, a simple colMins()
    #        on the whole matrix would always remove the minimum SWE seen SO FAR - not
    #        the leftover snow at the end of each respective ablation season.
    #        Thus, we build the swe_so_far_mat matrix only with the data of maximum 365 days back
    #        from the current condition (which is on day_id+1) (i.e., we include the period
    #        from the previous estimated accumulation maximum to the current one).
    #        This ensures that firnification removes the proper amount of SWE.
    if (firnification_day_logi[day_id]) {
      # This matrix has daily SWE as one column per grid cell and
      # one row per day, from the start (but not earlier than 365 days
      # before the current day) to the end of the current day.
      # We use rbind because vec_snow_swe[cells_cur] has not yet been updated
      # with the values of snow_swe_cur. So the matrix itself (before rbind) only
      # goes to offset_cur, i.e. the previous day's end.
      swe_so_far_mat  <- rbind(matrix(vec_snow_swe[max(1,offset_cur+1-364*run_params$grid_ncells):offset_cur],
                                      ncol = run_params$grid_ncells,
                                      byrow = TRUE),
                               snow_swe_cur)
      swe_min_vec     <- Rfast::colMins(swe_so_far_mat, value = TRUE)
      ids_swe_nonzero <- which(swe_min_vec > 0)
      ids_swe_nonzero_n <- length(ids_swe_nonzero)
      
      # If there is any snow right now at all, let's see what becomes firn.
      if (ids_swe_nonzero_n > 0) {
        if (verbose_level >= 1) {
          cat(paste0(format(weather_series_cur$timestamp[day_id], "%Y-%m-%d"), ": transforming leftover snow from previous year into firn on ", ids_swe_nonzero_n, " cells (mean SWE subtracted from them: ", round(mean(swe_min_vec[ids_swe_nonzero])), " mm w.e.)\n"))
        }
        
        # The second condition should actually read == since the
        # swe_min_vec always includes the snow_swe_cur when it is
        # calculated, but we leave it as <= to account for potential
        # floating point inaccuracies.
        ids_swe_depleted_to_firn            <- which((snow_swe_cur > 0) & (snow_swe_cur <= swe_min_vec))
        ids_swe_depleted_to_firn_on_glacier <- intersect(ids_swe_depleted_to_firn, glacier_cell_ids)
        swe_depleted_to_firn_n              <- length(ids_swe_depleted_to_firn)
        swe_depleted_to_firn_on_glacier_n   <- length(ids_swe_depleted_to_firn_on_glacier)
        if (swe_depleted_to_firn_n > 0) {
          if (verbose_level >= 1) {
            func_customlog("Firnification has just removed all snow on ",
                           swe_depleted_to_firn_n, " cells, ",
                           swe_depleted_to_firn_on_glacier_n, " of them on glacier! This is extremely unlikely (it means that the date of firnification is the date of minimum mass balance for each of those cells). Please check the meteorological series! This total removal might introduce second-order biases in the mass balance.", level = 1)
          }
          surf_type_cur[ids_swe_depleted_to_firn] <- surftype_init_values[ids_swe_depleted_to_firn]
        } # End if there is any cell where firnification removes the entire snow cover (i.e. today is minimum-SWE day)
        snow_swe_cur <- pmax(0, snow_swe_cur - swe_min_vec)
        
        # Also update swe post previous avalanche, otherwise
        # the next avalanche would miss part of the movable mass.
        swe_post_previous_avalanche <- pmax(0, swe_post_previous_avalanche - swe_min_vec)
        
        # Else: there is no leftover snow which becomes firn
      } else {
        if (verbose_level >= 1) {
          cat("There is no leftover snow from previous year, which would have become firn\n")
        }
      } # End else there is no leftover snow which becomes firn
    } # End if it is firnification day
    
    
    # Update full surface type vector with today's end status.
    vec_surf_type[cells_cur]     <- surf_type_cur
    vec_snow_swe[cells_cur]      <- snow_swe_cur
    vec_massbal_cumul[cells_cur] <- massbal_cumul_cur
    
    
    
  } # End of daily loop.
  # time_v[3] <- Sys.time()
  # cat("Timings:", sprintf("%.2f", diff(time_v)), "\n")
  
  # Collect output.
  mb_model_output <- list(vec_swe_all       = vec_snow_swe,
                          vec_surftype_all  = vec_surf_type,
                          vec_massbal_cumul = vec_massbal_cumul,
                          avalanche_net     = avalanche_cumul_effect,
                          gl_massbal_cumul  = gl_massbal_cumul,
                          gl_melt_daily     = gl_melt_daily,
                          gl_melt_cumul     = c(0.0, cumsum(gl_melt_daily)[1:model_days_n]),
                          gl_accum_daily    = gl_accum_daily,
                          gl_accum_cumul    = c(0.0, cumsum(gl_accum_daily)[1:model_days_n]),
                          gl_rainfall_daily = gl_rainfall_daily,
                          weather_series    = weather_series_cur)
  
  
  return(mb_model_output)
  
}
