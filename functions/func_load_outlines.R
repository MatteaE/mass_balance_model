###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the loading routine for the glacier vector outlines.         #
#                 It supports SHP, GPKG, and the custom XYZN format.                              #
#                 Each outline is loaded only once and recycled as needed in the closest years    #
#                 which don't have their own outline.                                             #
###################################################################################################


# Vector outlines are used:
# (1) to extract the DEM (glacierized area) from the DHM
# (2) for Voronoi weights calculation
# (3) to create the smooth mask of snow distribution which converges to 1.0 far from the glacier
# (4) for map plots

func_load_outlines <- function(run_params) {
  
  cat("  Loading glacier outlines...\n")
  
  outlines_out <- list(outlines = list(),
                       outline_year_id = rep(NA, run_params$n_years)) # Here we put all the loaded outlines.
  
  cat("    Looking for outline files...\n")
  
  run_params    <- func_find_input_files_single(run_params, "outline")
  outline_paths <- run_params$outline_paths
  outline_n     <- length(outline_paths)
  
  if (outline_n == 0) {
    func_customlog("No outline files found. Please check parameters dir_data_outline, filename_outline_prefix and filename_outline_suffix.", level = 2)
    func_stop()
  } else {
    cat("    Found", outline_n, "outline file(s). Available year(s):", run_params$outline_years, "\n")
  }
  
  # Load outlines.
  for (outline_id in 1:length(outline_paths)) {
    outline_path_split <- strsplit(outline_paths[outline_id], ".", fixed = TRUE)
    outline_filetype   <- outline_path_split[[1]][length(outline_path_split[[1]])]
    
    tryCatch({
      if (outline_filetype == "xyzn") {
        outlines_out$outlines[[outline_id]] <- func_load_xyzn(outline_paths[outline_id], CRS(run_params$grids_crs_epsg))
      } else {
        invisible(capture.output(outlines_out$outlines[[outline_id]] <- as(as_Spatial(st_zm(st_read(outline_paths[outline_id]))), "SpatialPolygons")))
      }
    },
    error = function(err) {
      func_customlog("Error loading outline: ", outline_paths[outline_id], level = 2)
      func_stop()
    })
    
    
    # In case the outline already has a valid CRS, check that
    # it matches the user-defined one from run_params.
    # If it doesn't match, reproject with a warning.
    # An outline without any CRS is assumed to use run_params$grids_crs_epsg (assigned later with set.crs()).
    crs_cur <- st_crs(outlines_out$outlines[[outline_id]])
    if (!is.na(crs_cur) && !same.crs(crs_cur$wkt, run_params$grids_crs_epsg)) {
      func_customlog("Wrong coordinates system found in outline: ", basename(outline_paths[outline_id]), level = 1)
      func_customlog("          It will be reprojected to the given parameter (", run_params$grids_crs_epsg, ")", level = 0)
      outlines_out$outlines[[outline_id]] <- as(spTransform(outlines_out$outlines[[outline_id]], CRS(run_params$grids_crs_epsg)), "SpatialPolygons")
    }
    
    
    
    # Aspect ratio: > 1 if tall glacier, < 1 if wide glacier. Used to add margins to the area plots,
    # in order to keep the plot titles within the page margins.
    outline_ext                             <- ext(outlines_out$outlines[[outline_id]])
    outlines_out$aspect_ratio[[outline_id]] <- (outline_ext[4] - outline_ext[3]) / (outline_ext[2] - outline_ext[1])
  }
  
  # For each modeled year find the closest outline year and use its outline.
  for (year_cur_id in 1:run_params$n_years) {
    year_cur <- run_params$years[year_cur_id]
    outline_year_closest_id <- which.min(abs(run_params$outline_years - year_cur))
    outlines_out$outline_year_id[year_cur_id] <- outline_year_closest_id
  }
  
  return(outlines_out)
  
}
