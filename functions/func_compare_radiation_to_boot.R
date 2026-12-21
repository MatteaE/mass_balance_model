###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains a routine to compare a sample of the radiation grids         #
#                 against the radiation boot file, to see whether we can skip loading individual  #
#                 grids (better performance, especially on large glaciers).                       #
###################################################################################################


func_compare_radiation_to_boot <- function(grid_paths,
                                           raster_blueprint,
                                           grids_out) {
  
  # Compare one grid every three months.
  # This accounts for the polar night.
  compare_ids <- c(1,92,183,274)
  
  for (compare_id_id in 1:length(compare_ids)) {
    compare_id <- compare_ids[compare_id_id]
    
    tryCatch({grid_day_sel <- rast(grid_paths[compare_id])},
             error = function(err) {
               func_customlog("Error reading radiation grid ", grid_paths[compare_id], ": ", conditionMessage(err), level = 2)
               func_stop()
             })
    
    
    if (!compareGeom(grid_day_sel,
                     raster_blueprint,
                     res = TRUE,
                     stopOnError = FALSE,
                     tolerance = 1e-6)) {
      
      ext1 <- ext(grid_day_sel)
      ext2 <- ext(raster_blueprint)
      func_customlog("Resampling radiation grid ", compare_id, " to common extent, to check the boot file.", level = 1)
      func_customlog("Left        ", sprintf("%11.3f", ext1[1]), " --> ", sprintf("%11.3f", ext2[1]), " (", sprintf("%+.3f", ext2[1] - ext1[1]), ")", level = 0)
      func_customlog("Right       ", sprintf("%11.3f", ext1[2]), " --> ", sprintf("%11.3f", ext2[2]), " (", sprintf("%+.3f", ext2[2] - ext1[2]), ")", level = 0)
      func_customlog("Bottom      ", sprintf("%11.3f", ext1[3]), " --> ", sprintf("%11.3f", ext2[3]), " (", sprintf("%+.3f", ext2[3] - ext1[3]), ")", level = 0)
      func_customlog("Top         ", sprintf("%11.3f", ext1[4]), " --> ", sprintf("%11.3f", ext2[4]), " (", sprintf("%+.3f", ext2[4] - ext1[4]), ")", level = 0)
      func_customlog("Resolution  ", sprintf("%11.3f", xres(grid_day_sel)), " --> ", sprintf("%11.3f", xres(raster_blueprint)), level = 0)
      
      grid_day_sel <- resample(grid_day_sel, raster_blueprint, method = "bilinear")
    }
    grid_day_sel_val <- values(grid_day_sel)
    grid_day_sel_val[is.na(grid_day_sel_val)] <- 0
    
    # If selected grid from boot file and from grid files
    # is not the same, immediately move on to reloading the
    # individual files.
    if (length(grid_day_sel_val) == length(grids_out[[compare_id]])) {
      if (!all(abs(grid_day_sel_val - grids_out[[compare_id]]) < 1e-3)) {
        func_customlog("Radiation grid ", compare_id, ": values do NOT match. Will reload the individual files.", level = 1)
        return(FALSE)
      }
    } else {
      func_customlog("Radiation grid ", compare_id, ": the number of cells does NOT match. Will reload the individual files.", level = 1)
      return(FALSE)
    }
    
  } # End loop on the grids to be compared.
  
  # If we made it to here, then all checked grids match.
  skip_loading_logi <- TRUE
  cat("    All checked grids match! Using the boot file.\n")
  
  return(skip_loading_logi)
  
}
