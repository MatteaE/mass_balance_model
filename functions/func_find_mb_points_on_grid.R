###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to find the grid cells from which to extract        #
#                 the modeled stakes series, as well as their distance from the stakes,           #
#                 and the same for any user-defined points where the output daily SMB is needed.  #
###################################################################################################

# Below, suffix _annual is for the annual stakes, _winter for the winter stakes, and _daily for the user-defined points of daily output.
# Some variables also have prefix stakes_ or points_ - the former is used for annual or winter stakes, the latter for the user-defined points.

# Find (vectorized) the distance of each annual (and then winter) stake from the 4 surrounding cell centers.
# Also find the distance of each user-defined point of daily output.
# We will use this info later to extract the modeled series for each point, with bilinear filtering.

# dx1 = x distance from the two cells to the left (i.e. with lower X coordinate than the stake),
# dy1 = y distance from the two cells below (i.e. with lower Y coordinate),
# dy2 = y distance from the two cells above (i.e. with higher Y coordinate).
# We compute dy2 first so that it can also be 0 (i.e. stake aligned with center of the two
# cells on the upper row of the 4 neighbors).
# If we computed dy1 first, then if it were 0 we would be placing the stake one row below
# its actual position (because the computation uses the %% operator, so a cell which is
# vertically aligned with the grid centers gets 0, and if dy1_annual were computed as 0
# it would mean that the cell is aligned with the lower row of the 4 neighbors,
# but (see lines below) the "lower row" is in fact an artifact due to duplicates = FALSE,
# while the stake is well aligned with the *upper* row).
# duplicates = FALSE is needed to always have 4 cells, else bad things would happen.
# This is important for the bilinear filtering since we use fourCellsFromXY(..., duplicates = FALSE),
# else the filtering would fail (duplicates = FALSE returns (if needed) additional cells which have higher index,
# i.e. which are lower in the raster matrix, i.e. which would be the lower row of the 4 neighbors).
func_find_mb_points_on_grid <- function(year_data,
                                        data_dhms,
                                        data_dems,
                                        run_params) {
  
  # dx/dy of winter stakes
  dx1_winter <- (year_data$massbal_winter_meas_cur$x - (ext(data_dhms$elevation[[year_data$dhm_grid_id]])[1] - (run_params$grid_cell_size / 2))) %% run_params$grid_cell_size
  dx2_winter <- run_params$grid_cell_size - dx1_winter
  dy2_winter <- ((ext(data_dhms$elevation[[year_data$dhm_grid_id]])[3] - (run_params$grid_cell_size / 2)) - year_data$massbal_winter_meas_cur$y) %% run_params$grid_cell_size
  dy1_winter <- run_params$grid_cell_size - dy2_winter
  
  # dx/dy of annual stakes
  dx1_annual <- (year_data$massbal_annual_meas_cur$x - (ext(data_dhms$elevation[[year_data$dhm_grid_id]])[1] - (run_params$grid_cell_size / 2))) %% run_params$grid_cell_size
  dx2_annual <- run_params$grid_cell_size - dx1_annual
  dy2_annual <- ((ext(data_dhms$elevation[[year_data$dhm_grid_id]])[3] - (run_params$grid_cell_size / 2)) - year_data$massbal_annual_meas_cur$y) %% run_params$grid_cell_size
  dy1_annual <- run_params$grid_cell_size - dy2_annual
  
  # dx/dy of user-defined points for daily output
  dx1_daily <- (year_data$points_daily_out$x - (ext(data_dhms$elevation[[year_data$dhm_grid_id]])[1] - (run_params$grid_cell_size / 2))) %% run_params$grid_cell_size
  dx2_daily <- run_params$grid_cell_size - dx1_daily
  dy2_daily <- ((ext(data_dhms$elevation[[year_data$dhm_grid_id]])[3] - (run_params$grid_cell_size / 2)) - year_data$points_daily_out$y) %% run_params$grid_cell_size
  dy1_daily <- run_params$grid_cell_size - dy2_daily
  
  
  # Now find indices of the cells from which to extract the modeled series.
  # We typically use the 4 neighbors, but if one or more of them are outside
  # the glacier's edge then we use only the nearest valid neighbor.
  # We ask duplicates = FALSE, else the bilinear filtering in func_extract_modeled_points()
  # can fail when a stake is exactly at the same (X and/or Y) coordinate as a cell center.
  # duplicates = FALSE returns four different cells. In case we have a stake exactly
  # aligned with a cell center, unless we are at the lower raster border (which we should
  # always avoid!) the additional cells returned with duplicates = FALSE (cells which would
  # not be part of the actual adjacent cells) have higher index than the "true" adjacent cells.
  # NOTE: our C++ implementation of fourCellsFromXY always behaves as duplicates = FALSE in any case.
  if (year_data$nstakes_winter > 0) {
    cells_winter <- rowSort(fourCellsFromXY(data_dhms$elevation[[year_data$dhm_grid_id]], as.matrix(year_data$massbal_winter_meas_cur[,c("x", "y")]), duplicates = FALSE))
    cells_winter_dem_value <- matrix(data_dems$elevation[[year_data$dem_grid_id]][as.integer(t(cells_winter))][,1], ncol = 4, byrow = TRUE)
    stakes_winter_edge_ids <- integer(0)
    for (stake_id in 1:year_data$nstakes_winter) {
      stake_na_cells_logi <- is.na(cells_winter_dem_value[stake_id,])
      if (length(which(stake_na_cells_logi)) > 0) {
        cell_distances <- spDistsN1(xyFromCell(data_dhms$elevation[[year_data$dhm_grid_id]], cells_winter[stake_id,]), as.matrix(year_data$massbal_winter_meas_cur[stake_id,c("x", "y")]))
        cell_scores <- cell_distances / (!stake_na_cells_logi)
        cell_selected <- which.min(cell_scores)
        cells_winter[stake_id,] <- cells_winter[stake_id, cell_selected]
        stakes_winter_edge_ids <- append(stakes_winter_edge_ids, stake_id)
      }
    }
    stakes_winter_edge_n <- length(stakes_winter_edge_ids)
    if (stakes_winter_edge_n > 0) {
      func_customlog("Year ", year_data$year_cur, ": there are ", stakes_winter_edge_n, " winter measurement(s) which are very close to the glacier margin.", level = 1)
      func_customlog("          Bilinear extraction of their modeled series is not possible, using nearest neighbor instead.", level = 0)
      func_customlog("          Full information:\n", level = 0)
      func_print_mb_points_df(year_data$massbal_winter_meas_cur[stakes_winter_edge_ids,c("id", "start_date", "end_date", "x", "y", "z_dem", "massbal")],
                              run_params)
    }
  }
  
  
  # Same, for annual stakes if present.
  if (year_data$nstakes_annual > 0) {
    cells_annual <- rowSort(fourCellsFromXY(data_dhms$elevation[[year_data$dhm_grid_id]], as.matrix(year_data$massbal_annual_meas_cur[,c("x", "y")]), duplicates = FALSE))
    cells_annual_dem_value <- matrix(data_dems$elevation[[year_data$dem_grid_id]][as.integer(t(cells_annual))][,1], ncol = 4, byrow = TRUE)
    stakes_annual_edge_ids <- integer(0)
    for (stake_id in 1:year_data$nstakes_annual) {
      stake_na_cells_logi <- is.na(cells_annual_dem_value[stake_id,])
      if (length(which(stake_na_cells_logi)) > 0) {
        cell_distances <- spDistsN1(xyFromCell(data_dhms$elevation[[year_data$dhm_grid_id]], cells_annual[stake_id,]), as.matrix(year_data$massbal_annual_meas_cur[stake_id,c("x", "y")]))
        cell_scores <- cell_distances / (!stake_na_cells_logi)
        cell_selected <- which.min(cell_scores)
        cells_annual[stake_id,] <- cells_annual[stake_id, cell_selected]
        stakes_annual_edge_ids <- append(stakes_annual_edge_ids, stake_id)
      }
    }
    stakes_annual_edge_n <- length(stakes_annual_edge_ids)
    if (stakes_annual_edge_n > 0) {
      func_customlog("Year ", year_data$year_cur, ": there are ", stakes_annual_edge_n, " annual measurement(s) which are very close to the glacier margin.", level = 1)
      func_customlog("          Bilinear extraction of their modeled series is not possible, using nearest neighbor instead.", level = 0)
      func_customlog("          Full information:\n", level = 0)
      func_print_mb_points_df(year_data$massbal_annual_meas_cur[stakes_annual_edge_ids,c("id", "start_date", "end_date", "x", "y", "z_dem", "massbal")],
                              run_params)
    }
  }
  
  
  # Same, for points of daily output if present.
  if (year_data$npoints_daily_out > 0) {
    cells_daily <- rowSort(fourCellsFromXY(data_dhms$elevation[[year_data$dhm_grid_id]], as.matrix(year_data$points_daily_out[,c("x", "y")]), duplicates = FALSE))
    cells_daily_dem_value <- matrix(data_dems$elevation[[year_data$dem_grid_id]][as.integer(t(cells_daily))][,1], ncol = 4, byrow = TRUE)
    points_daily_edge_ids <- integer(0)
    for (point_id in 1:year_data$npoints_daily_out) {
      point_na_cells_logi <- is.na(cells_daily_dem_value[point_id,])
      if (length(which(point_na_cells_logi)) > 0) {
        cell_distances <- spDistsN1(xyFromCell(data_dhms$elevation[[year_data$dhm_grid_id]], cells_daily[point_id,]), as.matrix(year_data$points_daily_out[point_id,c("x", "y")]))
        cell_scores <- cell_distances / (!point_na_cells_logi)
        cell_selected <- which.min(cell_scores)
        cells_daily[point_id,] <- cells_daily[point_id, cell_selected]
        points_daily_edge_ids <- append(points_daily_edge_ids, point_id)
      }
    }
    points_daily_edge_n <- length(points_daily_edge_ids)
    if (points_daily_edge_n > 0) {
      func_customlog("Year ", year_data$year_cur, ": found ", points_daily_edge_n, " user-defined point(s) of daily output which are at the very edge of the glacier. Bilinear extraction of their modeled series is not possible, using nearest neighbor instead.", level = 1)
      func_customlog("They are: ", paste0(year_data$points_daily_out$id[points_daily_edge_ids], collapse = " | "), "\n")
    }
  }
  
  
  year_data$points_dxdy <- list(annual = list(dx1_annual, dx2_annual, dy1_annual, dy2_annual),
                                winter = list(dx1_winter, dx2_winter, dy1_winter, dy2_winter),
                                daily = list(dx1_daily, dx2_daily, dy1_daily, dy2_daily))
  
  # Need all the ifs because this function is called even if no point is defined.
  if (year_data$nstakes_annual > 0) {
    year_data$annual_stakes_cells <- cells_annual
  }
  if (year_data$nstakes_winter > 0) {
    year_data$winter_stakes_cells <- cells_winter
  }
  if (year_data$npoints_daily_out > 0) {
    year_data$points_daily_cells <- cells_daily
  }
  
  return(year_data)
  
}
