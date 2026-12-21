###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to select the grids and mass balance measurements   #
#                 of the current year.                                                            #
###################################################################################################


func_select_year_data <- function(data_all,
                                  grids_static_list,
                                  year_id,
                                  run_params) {
  
  # Here we put all this year's data,
  # and we return this list at the end of the function.
  year_data                                 <- list()
  
  year_data$year_id                         <- year_id
  year_data$year_cur                        <- run_params$years[year_id]
  cat("\nLooking for input data of the current year...\n")
  
  
  
  # Select grids of the current year --------------------------------------------------------------
  # Those are selected from the list of available grids.
  # We could be using different ids for DEM and DHM (since DEM = DHM + outline, it depends
  # on the available outlines); and also w.r.t. surface type because the
  # elevation grids can also be interpolated annually (unlike surface type).
  # So we have different _id variables.
  # The static avalanche grids use the same indices as the DHM ones.
  year_data$dhm_grid_id                     <- data_all$data_dhms$grid_year_id[year_id]
  year_data$dem_grid_id                     <- data_all$data_dems$grid_year_id[year_id]
  year_data$surftype_grid_id                <- data_all$data_surftype$grid_year_id[year_id]
  year_data$outline_id                      <- data_all$data_outlines$outline_year_id[year_id]
  
  # Glacier area, used to convert the daily melt from mm w.e. to m3.
  # We compute this as cell size in m2 times number of glacierized cells.
  year_data$glacier_area                    <- length(data_all$data_dems$glacier_cell_ids[[year_data$dem_grid_id]]) * prod(res(data_all$data_dems$elevation[[year_data$dem_grid_id]]))
  
  # Extract avalanche grids for this year
  # (pre-computed before the start of the loop).
  year_data$grids_avalanche_cur             <- sapply(grids_static_list$grids_avalanche, `[[`, year_data$dhm_grid_id)
  
  # Extract topographic distribution of solid precipitation.
  # This is already reduced-intensity with parameter topographic_snowdist_fact.
  # Grids of topographic snow distribution are indexed with dem_grid_id (not dhm_grid_id)
  # since there is one for each DEM (not DHM).
  year_data$dist_topographic_values_red     <- values(grids_static_list$grids_snowdist_topographic[[year_data$dem_grid_id]], mat = FALSE)
  
  # Extract ice albedo factor grid for this year.
  year_data$grid_ice_albedo_fact_cur_values <- values(grids_static_list$grids_ice_albedo_fact[[year_data$dhm_grid_id]], mat = FALSE)
  
  
  
  # Select mass balance measurements of the current year ------------------------------------------
  massbal_annual_ids                        <- func_select_year_mb_measurements(data_all$data_massbalance_annual,
                                                                                year_data$year_cur,
                                                                                run_params,
                                                                                "annual")
  massbal_winter_ids                        <- func_select_year_mb_measurements(data_all$data_massbalance_winter,
                                                                                year_data$year_cur,
                                                                                run_params,
                                                                                "winter")
  year_data$massbal_annual_meas_cur         <- data_all$data_massbalance_annual[massbal_annual_ids,] # Empty if we have no annual stakes for the year.
  year_data$massbal_winter_meas_cur         <- data_all$data_massbalance_winter[massbal_winter_ids,] # Empty if we have no winter stakes for the year.
  
  
  # . Spatial bounds check ------------------------------------------------------------------------
  # If a stake falls outside the DEM (glacierized) cells, discard it with a warning.
  stakes_annual_cells_ids   <- cellFromXY(data_all$data_dems$elevation[[year_data$dem_grid_id]], as.matrix(year_data$massbal_annual_meas_cur[,c("x", "y")]))
  stakes_annual_dem_values  <- data_all$data_dems$elevation[[year_data$dem_grid_id]][stakes_annual_cells_ids]
  stakes_annual_outside_ids <- which(is.na(stakes_annual_dem_values))
  stakes_annual_outside_n   <- length(stakes_annual_outside_ids)
  if (stakes_annual_outside_n > 0) {
    func_customlog(paste0("Year ", year_data$year_cur, ": found ", stakes_annual_outside_n, " annual measurement(s) which are outside the glacier outline. They will be discarded, but you should investigate."), level = 1)
    func_customlog("They are:")
    func_customlog(paste0(year_data$massbal_annual_meas_cur$id[stakes_annual_outside_ids], " | ", year_data$massbal_annual_meas_cur$x[stakes_annual_outside_ids], " | ", year_data$massbal_annual_meas_cur$y[stakes_annual_outside_ids], "\n"))
    year_data$massbal_annual_meas_cur <- year_data$massbal_annual_meas_cur[-stakes_annual_outside_ids,]
  }
  # Add DEM elevation of the stakes, we use it
  # instead of reported stake elevation.
  year_data$massbal_annual_meas_cur$z_dem   <- extract(data_all$data_dems$elevation[[year_data$dem_grid_id]], as.matrix(year_data$massbal_annual_meas_cur[,c("x", "y")]), method = "bilinear")[,1]
  
  
  stakes_winter_cells_ids <- cellFromXY(data_all$data_dems$elevation[[year_data$dem_grid_id]], as.matrix(year_data$massbal_winter_meas_cur[,c("x", "y")]))
  stakes_winter_dem_values <- data_all$data_dems$elevation[[year_data$dem_grid_id]][stakes_winter_cells_ids]
  stakes_winter_outside_ids <- which(is.na(stakes_winter_dem_values))
  stakes_winter_outside_n   <- length(stakes_winter_outside_ids)
  if (stakes_winter_outside_n > 0) {
    func_customlog(paste0("Year ", year_data$year_cur, ": found ", stakes_winter_outside_n, " winter measurement(s) which are outside the glacier outline. They will be discarded, but you should investigate."), level = 1)
    func_customlog("They are:")
    func_customlog(paste0(year_data$massbal_winter_meas_cur$id[stakes_winter_outside_ids], " | ", year_data$massbal_winter_meas_cur$x[stakes_winter_outside_ids], " | ", year_data$massbal_winter_meas_cur$y[stakes_winter_outside_ids], "\n"))
    year_data$massbal_winter_meas_cur <- year_data$massbal_winter_meas_cur[-stakes_winter_outside_ids,]
  }
  year_data$massbal_winter_meas_cur$z_dem   <- extract(data_all$data_dems$elevation[[year_data$dem_grid_id]], as.matrix(year_data$massbal_winter_meas_cur[,c("x", "y")]), method = "bilinear")[,1]
  
  
  # . Temporal bounds check for winter measurements -----------------------------------------------
  # A winter measurement shall not span more than 365 days
  # (the purpose of winter measurements is to calibrate
  # the precipitation correction against a period with
  # little to no melt - a full year is already too long).
  ids_winter_bad <- which((year_data$massbal_winter_meas_cur$end_date - year_data$massbal_winter_meas_cur$start_date) > 365)
  if (length(ids_winter_bad) > 0) {
    func_customlog("Year ", year_data$year_cur, ": there are ", length(ids_winter_bad), " winter measurements with a wrong observation period (> 1 year).", level = 2)
    func_customlog("        Please fix them manually. They are:", level = 0)
    func_print_mb_points_df(year_data$massbal_winter_meas_cur[ids_winter_bad,c("id", "start_date", "end_date", "x", "y", "z_dem", "massbal")],
                            run_params)
    func_stop()
  }
  
  
  year_data$nstakes_annual   <- nrow(year_data$massbal_annual_meas_cur)
  year_data$nstakes_winter   <- nrow(year_data$massbal_winter_meas_cur)
  
  
  # Generate unique ids for the stakes, of the form sa01 and sw01 etc., with appropriate 0-padding.
  # These will be used internally for matching operations; it is anyway bad practice to
  # have duplicate stake names.
  if (year_data$nstakes_annual > 0) {
    year_data$massbal_annual_meas_cur$id_unique <- paste0("sa", sprintf(paste0("%0", nchar(year_data$nstakes_annual), "d"),
                                                                       1:year_data$nstakes_annual))
  }
  if (year_data$nstakes_winter > 0) {
    year_data$massbal_winter_meas_cur$id_unique <- paste0("sw", sprintf(paste0("%0", nchar(year_data$nstakes_winter), "d"),
                                                                       1:year_data$nstakes_winter))
  }
  
  cat("Mass balance measurements available:", year_data$nstakes_annual, "annual,", year_data$nstakes_winter, "winter.\n")
  
  
  
  # Select output points, discard any which fall outside the glacierized area ---------------------
  year_data$points_daily_out <- data_all$data_points_daily_out
  
  points_daily_cells_ids   <- cellFromXY(data_all$data_dems$elevation[[year_data$dem_grid_id]], as.matrix(year_data$points_daily_out[,c("x", "y")]))
  points_daily_dem_values  <- data_all$data_dems$elevation[[year_data$dem_grid_id]][points_daily_cells_ids]
  points_daily_outside_ids <- which(is.na(points_daily_dem_values))
  points_daily_outside_n   <- length(points_daily_outside_ids)
  if (points_daily_outside_n > 0) {
    func_customlog(paste0("Found ", points_daily_outside_n, " defined point(s) of daily output which are outside the glacier outline. They will be discarded, but you should check them to make sure that this is intended behavior."), level = 1)
    func_customlog("They are:\n")
    func_customlog(paste0(year_data$points_daily_out$id[points_daily_outside_ids], " | ", year_data$points_daily_out$x[points_daily_outside_ids], " | ", year_data$points_daily_out$y[points_daily_outside_ids], "\n"))
    year_data$points_daily_out <- year_data$points_daily_out[-points_daily_outside_ids,]
  }
  
  year_data$npoints_daily_out <- nrow(year_data$points_daily_out)
  
  return(year_data)
}
