###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the preprocessing of the elevation model to make it          #
#                 suitable for the avalanche redistribution model.                                #
#                 Specifically, there should not be any sinks when considering connectivity       #
#                 with the 4 closest neighbors (rook's case), and there should be no adjacent     #
#                 cells with the same elevation.                                                  #
###################################################################################################

func_elevation_preprocess <- function(run_params,
                                      elevation) {
  
  #### REMOVE FLAT PATCHES ####
  # Find flat patches and replace them with smoothed DEM.
  # We iterate while we enlarge the smoothing window and amount,
  # so that even large flat patches (unprocessed lakes in the DEM)
  # will eventually disappear.
  elevation_unpatched <- elevation # elevation_unpatched will be the output.
  ids_patch_flat <- func_elevation_find_flat_patches(elevation, run_params)
  elevation_mean <- mean(values(elevation_unpatched), na.rm = T) # To add padding at the DEM borders with a value not too far from the DEM itself.
  n_flat_iter <- 1
  n_flat_max  <- ceiling(min(100, nrow(elevation)/2, ncol(elevation)/2)) # The smoothing window increases with the number of iterations - do not make it larger than the entire grid.
  
  while ((n_flat_iter <= n_flat_max) && (length(ids_patch_flat) > 0)) {
    
    # cat("\nRemoval of flat patches, iteration", n_flat_iter, " --", length(ids_patch_flat), "flat patches remaining...")
    smoothing_mat      <- gaussian.kernel(n_flat_iter, max(5, 2 * n_flat_iter + 1))
    elevation_smoothed <- focal(elevation_unpatched, w = smoothing_mat, fun = sum, na.rm = TRUE, expand = FALSE, fillvalue = elevation_mean)
    elevation_unpatched[ids_patch_flat] <- elevation_smoothed[ids_patch_flat][,1]
    n_flat_iter                         <- n_flat_iter + 1
    ids_patch_flat                      <- func_elevation_find_flat_patches(elevation_unpatched, run_params) # Check again for any remaining flat patches.
    
  }
  
  if (length(ids_patch_flat) > 0) {
    func_customlog("DEM processing failed: flat patches still present after hitting the iteration cap (n = ", n_flat_iter-1, ").", level = 2)
    func_customlog("        Please manually fix the flat patches in the DEM, or provide a DEM with correct hydrological (avalanche) routing.", level = 0)
    func_stop()
  }
  
  cat("    All flat patches gone after", n_flat_iter-1, "iteration(s).\n")
  
  # writeRaster(elevation_unpatched, "1-elevation-unpatched.tif", overwrite = T)
  
  
  #### FILL SINKS ####
  # First we fill the cells which are sinks on a 8-connectivity grid, with topmodel::sinkfill().
  # Unfortunately that algorithm ignores the 4-connectivity sinks (cells which drain diagonally
  # but not on the 4 closest neighbors).
  # So we find those 4-sinks with focal(), by checking who is lowest in the 4-neighborhood,
  # and we remove those sinks by raising them to the mean of the 4-neighbors.
  # This might stop drainage of some other cell, so we repeat topmodel::sinkfill(),
  # and we iterate until there are no sinks of any kind left.
  invisible(capture.output(
    elevation_filled <- setValues(elevation_unpatched,    # elevation_filled is the raster returned at the end.
                                  topmodel::sinkfill(as.matrix(elevation_unpatched, wide = TRUE),
                                                     res = xres(elevation_unpatched),
                                                     degree = 0.5))
  ))
  
  # Border cells are the outlets of the routing: topmodel::sinkfill() never modifies
  # rows/columns 1 and n, and the avalanche loop skips them too.
  # So they are never tested as 4-connectivity sinks.
  ids_border <- unique(c(cellFromRowColCombine(elevation_filled, c(1, nrow(elevation_filled)), 1:ncol(elevation_filled)),
                         cellFromRowColCombine(elevation_filled, 1:nrow(elevation_filled), c(1, ncol(elevation_filled)))))
  
  elevation_filled_focal_min <- focal(elevation_filled, w = rbind(c(NA,1,NA),c(1,1,1),c(NA,1,NA)),
                                      fun = min,
                                      expand = FALSE,
                                      fillvalue = NA,
                                      na.rm=T)
  ids_sink_4neighbors <- setdiff(which(values(elevation_filled - (elevation_filled_focal_min + 0.01)) < 0), ids_border)
  
  n_sinkfill_iter <- 1
  cat("    Filling all sinks...\n")
  
  n_sinkfill_max <- 50
  while ((n_sinkfill_iter <= n_sinkfill_max) && (length(ids_sink_4neighbors) > 0)) {
    
    # cat("    Iteration", n_sinkfill_iter, "to fill all sinks...\n")
    
    # Raise isolated 4-connectivity sinks to the mean of the 4-neighbors.
    elevation_filled_mean_nofocal <- focal(elevation_filled, w = rbind(c(0,1/4,0),c(1/4,0,1/4),c(0,1/4,0)))
    elevation_filled[ids_sink_4neighbors] <- elevation_filled_mean_nofocal[ids_sink_4neighbors][,1]
    # Fill again in case we have created new sinks.
    invisible(capture.output(
      elevation_filled <- setValues(elevation_filled, topmodel::sinkfill(as.matrix(elevation_filled, wide = TRUE), res = xres(elevation_filled), degree = 0.5))
      ))
    # Look again for 4-connectivity sinks.
    elevation_filled_focal_min <- focal(elevation_filled, w = rbind(c(NA,1,NA),c(1,1,1),c(NA,1,NA)),
                                        fun = min,
                                        expand = FALSE,
                                        fillvalue = NA,
                                        na.rm=T)
    ids_sink_4neighbors <- setdiff(which(values(elevation_filled - (elevation_filled_focal_min + 0.01)) < 0), ids_border)
    
    n_sinkfill_iter <- n_sinkfill_iter + 1
    
  } # End iteration to fill sinks.
  
  if (length(ids_sink_4neighbors) > 0) {
    func_customlog("DEM processing failed: sinks still present after hitting the iteration cap (n = ", n_sinkfill_iter-1, ").", level = 2)
    func_customlog("        Please manually fix sinks in the DEM, or provide a DEM with correct hydrological (avalanche) routing.", level = 0)
    func_stop()
  }
  
  cat("    All sinks gone after", n_sinkfill_iter-1, "iteration(s).\n")
  
  dem_diff <- values(elevation_filled - elevation)
  
  cat("    Altered cells:", length(which(abs(dem_diff) > 1e-9)), "\n")
  cat("    New DEM bias compared to the original: within", paste0("[", round(as.numeric(min(dem_diff)), 3), ", ", round(as.numeric(max(dem_diff)), 3), "]"), "m\n")

  return(elevation_filled)
  
}
