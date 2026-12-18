###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the selection of the indices of the mass balance points      #
#                 which will be considered for the given year YYYY.                               #
#                 A measurement is included in the set of the current year if the end date of     #
#                 its observation period is between run_params$stake_end_earliest and             #
#                 run_params$stake_end_latest.                                                    #
#                 There is one additional condition on winter measurements - no end date after    #
#                 the end of the hydrological year.                                               #
################################################################################################### 



###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the selection of the indices of the mass balance points      #
#                 which will be considered for the given year YYYY.                               #
#                 The window of accepted end dates is computed by func_compute_mb_end_window().   #
###################################################################################################


# period_sel is either "annual" or "winter".
func_select_year_mb_measurements <- function(data_massbal,
                                             year,
                                             run_params,
                                             period_sel) {
  
  end_window <- func_compute_mb_end_window(year, run_params, period_sel)
  ids_year   <- which((data_massbal$end_date >= end_window[1]) & (data_massbal$end_date <= end_window[2]))
  
  
  # Verify that there are no duplicated coordinate sets -------------------------------------------
  massbal_sel <- data_massbal[ids_year,]
  crds_char   <- paste0(sprintf("%.3f", massbal_sel$x), "_", sprintf("%.3f", massbal_sel$y))
  ids_dup     <- which(duplicated(crds_char))
  if (length(ids_dup) > 0) {
    dup1 <- which(crds_char == crds_char[ids_dup[1]])
    func_customlog("Year ", year, ": found ", length(ids_dup), " mass balance entries which have duplicated coordinates.", level = 2)
    func_customlog("        This is not supported, please fix them manually. The first problematic group is:\n", level = 0)
    
    func_print_mb_points_df(massbal_sel[dup1,],
                            run_params)
    
    func_stop()
  }
  
  return(ids_year)
  
}
