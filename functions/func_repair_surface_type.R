###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to repair the surface type file in case it is in    #
#                 conflict with the DEM (i.e. some rock cells inside glacier outline, and/or      #
#                 some glacier cells outside).                                                    #
###################################################################################################

func_repair_surface_type <- function(run_params,
                                     data_dems,
                                     data_surftype) {
  
  cat("  Checking consistency of surface type and outline...\n")
  
  # The repair depends on the glacier outline (i.e. on the DEM), so we produce
  # one repaired copy of the surface type grid for each combination of
  # (surface type grid, DEM grid) actually used by the modeled years.
  # The original grids are never modified, so a same surface type grid
  # can be repaired independently against different outlines.
  # When the input already has one surface type grid per outline, the number of grids is unchanged.
  grids_repaired        <- list()
  combinations_repaired <- character(0)                      # One element per repaired grid: "<surftype_id> <dem_id>".
  grid_year_id_repaired <- rep(NA_integer_, run_params$n_years)
  
  for (year_id in 1:run_params$n_years) {
    
    surftype_id        <- data_surftype$grid_year_id[year_id]
    dem_id             <- data_dems$grid_year_id[year_id]
    combination_cur    <- paste(surftype_id, dem_id)
    combination_cur_id <- match(combination_cur, combinations_repaired)
    
    # Combination not yet processed: repair a copy of the original grid.
    if (is.na(combination_cur_id)) {
      
      # terra's `[<-` deep-copies the raster, so data_surftype$grids is not modified below.
      grid_cur <- data_surftype$grids[[surftype_id]]
      
      # Look for rock cells inside the glacier outline.
      surftype_rock_ids                <- which(values(grid_cur) == 4)
      surftype_rock_inside_outline_ids <- intersect(data_dems$glacier_cell_ids[[dem_id]], surftype_rock_ids)
      ncells_bad                       <- length(surftype_rock_inside_outline_ids)
      
      # If any found, replace them with the closest value
      # which is not rock. To do this, we set all rock to NA,
      # then we compute the distance() and direction() rasters
      # to the closest non-NA cells, we compute the position of
      # these cells and we extract() the value at these positions.
      if (ncells_bad > 0) {
        
        func_customlog(paste0("Found ", ncells_bad, " rock cells inside glacier outline, in surface type grid #", surftype_id, " (DEM grid #", dem_id, "). Fixing them..."), level = 1)
        
        grid_cur[surftype_rock_ids] <- NA
        dist_ras <- distance(grid_cur)
        dir_ras  <- direction(grid_cur, from = FALSE)
        
        bad_cells_coords    <- crds(grid_cur, na.rm = FALSE)[surftype_rock_inside_outline_ids, , drop = FALSE]
        replacement_cells_x <- bad_cells_coords[,1] + dist_ras[surftype_rock_inside_outline_ids] * sin(dir_ras[surftype_rock_inside_outline_ids])
        replacement_cells_y <- bad_cells_coords[,2] + dist_ras[surftype_rock_inside_outline_ids] * cos(dir_ras[surftype_rock_inside_outline_ids])
        
        replacement_values  <- extract(grid_cur, cbind(replacement_cells_x[,1], replacement_cells_y[,1]), method = "simple")[,1]
        grid_cur[surftype_rock_inside_outline_ids] <- replacement_values
      }
      
      # Now set to rock the surface type of all
      # cells outside the glacier outline.
      # This also fixes any glacier-surface (i.e.
      # value != 4) outside the glacier outline.
      grid_cur[data_dems$no_glacier_cell_ids[[dem_id]]] <- 4
      
      # Validate the surface type codes on the glacier cells.
      # Allowed here: 0 (ice), 1 (firn), 5 (debris). Rock (4) inside the outline
      # has just been replaced. Cells with NA or any other code would never melt,
      # since the melt model only handles 0, 1, 2 (snow, set by the model) and 5.
      surftype_gl_values <- values(grid_cur, mat = FALSE)[data_dems$glacier_cell_ids[[dem_id]]]
      ids_gl_bad         <- which(!(surftype_gl_values %in% c(0, 1, 5)))
      if (length(ids_gl_bad) > 0) {
        years_affected <- run_params$years[(data_surftype$grid_year_id == surftype_id) & (data_dems$grid_year_id == dem_id)]
        codes_bad      <- sort(unique(surftype_gl_values[ids_gl_bad]), na.last = TRUE)
        func_customlog("Surface type grid #", surftype_id, " (with DEM grid #", dem_id, ", year(s) ", paste0(years_affected, collapse = ", "), ") has ",
                       length(ids_gl_bad), " glacier cell(s) with invalid values: ", paste0(codes_bad, collapse = ", "), ".", level = 2)
        func_customlog("        Allowed values on the glacier: 0 (ice), 1 (firn), 5 (debris); 4 (rock) is replaced automatically. Please fix the surface type grid.", level = 0)
        func_stop()
      }
      
      grids_repaired[[length(grids_repaired) + 1]] <- grid_cur
      combinations_repaired <- c(combinations_repaired, combination_cur)
      combination_cur_id    <- length(combinations_repaired)
      
    } # End if combination not yet processed.
    
    grid_year_id_repaired[year_id] <- combination_cur_id
    
  } # End loop over modeled years.
  
  data_surftype$grids        <- grids_repaired
  data_surftype$grid_year_id <- grid_year_id_repaired
  
  return(data_surftype)
}
