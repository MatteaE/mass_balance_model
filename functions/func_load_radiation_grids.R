###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the loading routine for the grid(s) of daily potential       #
#                 radiation sum.                                                                  #
#                 If needed, grids are resampled to match the extent and resolution of the        #
#                 elevation grids.                                                                #
#                 As output we get a list with one 1-column matrix per day of year (366 matrices, #
#                 last two equal). We don't use rasters in order to enable Rcpp to use the        #
#                 radiation values.                                                               #
###################################################################################################

# Algorithm:
# look for available radiation boot file,
# if it's there then load it,
# then load a few sample radiation grids anyway
# and compare them to the corresponding grids
# in the boot file; if they match then keep
# the grids loaded from the boot file and
# skip loading all others, if they don't match
# then reload all radiation grids from individual files
# and save boot file for next time.
func_load_radiation_grids <- function(run_params,
                                      raster_blueprint) {
  
  cat("  Loading radiation grids...\n")
  
  if (!dir.exists(run_params$dir_data_radiation)) {
    func_customlog("Radiation folder does not exist: ", run_params$dir_data_radiation, level = 2)
    func_stop()
  }
  
  rad_abspath <- normalizePath(run_params$dir_data_radiation)
  
  # This will be TRUE only if the boot file is available
  # and a few selected grids from the boot file match (within 1e-3)
  # the corresponding ones from the individual grid files.
  skip_loading_logi <- FALSE
  
  # Path to potentially available boot file
  # (much quicker to load).
  radiation_boot_file_path <- file.path(rad_abspath, "radiation_grids.RData")
  
  # 365 paths to radiation grid files.
  # We allow different extensions.
  grid_exts             <- c(".tif", ".grid", ".asc")
  grid_files            <- list.files(rad_abspath,
                                      pattern = paste0("^",
                                                       run_params$filename_radiation_prefix,
                                                       "[0-9]{3}",
                                                       run_params$filename_radiation_suffix,
                                                       "(\\", paste0(grid_exts, collapse = "$|\\"), "$)"))
  
  

  # Check number of found grids.
  if (length(grid_files) != 365) {
    if (length(grid_files) == 0) {
      func_customlog("No radiation grids found in the radiation folder: ", rad_abspath, ". Please check parameters dir_data_radiation, filename_radiation_prefix and filename_radiation_suffix.\n", level = 2)
      func_stop()
    } else {
      func_customlog("Expected 365 radiation files in the radiation folder: ", rad_abspath, ". Found ", length(grid_files), " instead. This is unexpected, please check.\n", level = 2)
      func_stop()
    }
  }
  
  # Check found extensions.
  ext_regexp <- paste0("(\\", paste0(grid_exts, collapse = "$)|(\\"), "$)")
  grid_exts_found <- unique(regmatches(grid_files, regexpr(ext_regexp, grid_files)))
  if (length(grid_exts_found) > 1) {
    func_customlog("Inconsistent file extensions found in the radiation folder: ", rad_abspath, ". Please check it.\n", level = 2)
    func_stop()
  }
  
  
  grid_paths <- file.path(rad_abspath,
                          grid_files)
  
  # Do we have an RData file to speed up loading of radiation grids?
  # If so, use it if possible!
  if (file.exists(radiation_boot_file_path)) {
    
    cat("    Radiation boot file found! Loading and checking a few sample grids...\n")
    
    # Careful loading of an RData file.
    # If force_reload_logi becomes TRUE, then skip straight to reloading
    # the individual files - skip_loading_logi remains FALSE.
    force_reload_logi <- tryCatch({
      suppressWarnings(load(radiation_boot_file_path))
      FALSE
    }, error = function(err) {
      func_customlog("Error reading radiation boot file ", radiation_boot_file_path, ": ", conditionMessage(err), level = 1)
      func_customlog("          Reloading data from individual files.", level = 0)
      file.remove(radiation_boot_file_path)
      TRUE
    })
    
    # Handle various failure modes of the data from the radiation boot file.
    if (!force_reload_logi) {
      if (!exists("grids_out") ||
          (class(grids_out) != "list") ||
          (length(grids_out) != 366) ||
          !all(sapply(grids_out, class) == matrix(c("matrix", "array"), nrow = 2, ncol = 366)) ||
          (class(unlist(grids_out)) != "numeric")) {
        func_customlog("Radiation data in the boot file are corrupted - will reload the individual files.", level = 1)
        force_reload_logi <- TRUE
      }
    }
    
    # Compare boot file and a few radiation grids only if the data from the boot file appear correct.
    if (!force_reload_logi) {

      skip_loading_logi <- func_compare_radiation_to_boot(grid_paths,
                                                          raster_blueprint,
                                                          grids_out)
      
      
    } # End if force_reload_logi is FALSE
  } # End if radiation boot file exists
  
  
  
  if (!skip_loading_logi) {
    
    # Here we will put the output.
    grids_out <- list()
    
    # Actual loading happens here.
    # We resample grids on the fly if needed.
    for (doy in 1:365) {
      
      cat("\r    Loading daily radiation files...", doy, "/", 365)
      tryCatch({ras_cur <- rast(grid_paths[doy])},
               error = function(err) {
                 func_customlog("Error reading radiation grid: ", grid_paths[doy], level = 2)
                 func_stop()
               })
      
      if ((ext(ras_cur) != ext(raster_blueprint)) || (xres(ras_cur) != xres(raster_blueprint))) {
        # cat("\nResampling radiation grid!")
        ras_cur <- resample(ras_cur, raster_blueprint, method = "bilinear")
      }
      grids_out[[doy]] <- values(ras_cur)
      
      # We don't want any NAs in the radiation (they can arise when resampling to larger extent).
      grids_out[[doy]][is.na(grids_out[[doy]])] <- 0
      
    }
    cat("\n")
    
    grids_out[[366]] <- grids_out[[365]]
    
    cat("    Saving radiation boot file for faster loading next time...\n")
    
    # Save radiation boot file to speed up next model run.
    tryCatch({save(grids_out, file = radiation_boot_file_path)},
             error = function(err) {
               func_customlog("Error saving radiation boot file ", radiation_boot_file_path, ": ", conditionMessage(err), level = 1)
               func_customlog("        Continuing anyway...", level = 0)
             })
  }
  
  cat("    Radiation grids are ready.\n")
  return(grids_out)
  
}
