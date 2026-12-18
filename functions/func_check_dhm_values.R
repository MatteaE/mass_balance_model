###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the validation of a DHM grid just after loading: it must     #
#                 have a single band, no NA cells, and plausible elevation values.                #
###################################################################################################

# A DHM with gaps (NA) is not supported: NA values propagate through the
# hydrological correction (sinkfill keeps them), produce NA slopes next to
# the gaps, and break the avalanche routine (which then deposits spurious
# mass downstream of the gaps, or produces NaN mass balance).
# Values far below sea level are almost always an undeclared nodata code (e.g. -9999).
func_check_dhm_values <- function(grid,
                                  grid_path) {
  
  if (nlyr(grid) != 1) {
    func_customlog("Elevation grid ", grid_path, " has ", nlyr(grid), " bands, but a DHM must have exactly one.", level = 2)
    func_customlog("        Please provide a single-band elevation grid.", level = 0)
    func_stop()
  }
  
  na_n <- global(grid, "isNA")[1,1]
  if (na_n > 0) {
    func_customlog("Elevation grid ", grid_path, " has ", na_n, " NA cell(s) out of ", ncell(grid), ".", level = 2)
    func_customlog("        The DHM must cover the whole rectangular grid with no gaps.", level = 0)
    func_customlog("        Please fill the gaps, or prepare the DHM with the make_input tool.", level = 0)
    func_stop()
  }
  
  ele_range <- as.numeric(global(grid, "range", na.rm = TRUE))
  if ((ele_range[1] < -500) || (ele_range[2] > 9000)) {
    func_customlog("Elevation grid ", grid_path, " has implausible values: range ", round(ele_range[1]), " to ", round(ele_range[2]), " m.", level = 2)
    func_customlog("        This is usually a nodata code (e.g. -9999) which is not declared as nodata in the file. Please fix the grid.", level = 0)
    func_stop()
  }
  
}
