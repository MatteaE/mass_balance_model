###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains a one-time check (before the main loop) of how the mass      #
#                 balance measurements are assigned to the modeled years. It warns about          #
#                 measurements within the modeled period which no year uses, and about            #
#                 measurements used by more than one year.                                        #
###################################################################################################

# The assignment depends only on the end dates and on the parameters,
# so the result is identical to the per-year selection in func_select_year_mb_measurements().
func_check_mb_measurements_assignment <- function(data_all,
                                                  run_params) {
  
  for (period_sel in c("annual", "winter")) {
    
    # No file supplied: the loader has returned a dummy entry, nothing to check.
    if (nchar(run_params[[paste0("filename_massbalance_", period_sel)]]) == 0) next
    
    data_massbal <- data_all[[paste0("data_massbalance_", period_sel)]]
    if (nrow(data_massbal) == 0) next
    
    # One window of accepted end dates per modeled year.
    windows <- lapply(run_params$years, func_compute_mb_end_window, run_params = run_params, period_sel = period_sel)
    
    # One row per measurement, one column per modeled year: TRUE if the year selects the measurement.
    claims_mat <- matrix(unlist(lapply(windows, function(w) (data_massbal$end_date >= w[1]) & (data_massbal$end_date <= w[2]))),
                         nrow = nrow(data_massbal))
    n_claims   <- rowSums(claims_mat)
    
    # Only measurements whose end date falls within the overall modeled span are relevant
    # (the others simply belong to years which are not modeled in this run).
    in_span <- (data_massbal$end_date >= windows[[1]][1]) & (data_massbal$end_date <= windows[[length(windows)]][2])
    
    ids_unassigned <- which(in_span & (n_claims == 0))
    ids_multiple   <- which(n_claims > 1)
    
    if (length(ids_unassigned) > 0) {
      func_customlog("There are ", length(ids_unassigned), " ", period_sel, " mass balance measurement(s) within the modeled period which are not assigned to any year, so they will not be used.", level = 1)
      func_customlog("          Check parameters stake_end_earliest and stake_end_latest (winter measurements also cannot end after the hydrological year). The points in question are:\n", level = 0)
      func_print_mb_points_df(data_massbal[ids_unassigned, c("id", "start_date", "end_date", "x", "y", "z", "massbal")], run_params)
    }
    
    if (length(ids_multiple) > 0) {
      func_customlog("There are ", length(ids_multiple), " ", period_sel, " mass balance measurement(s) assigned to more than one year, so they will be used in each of them.", level = 1)
      func_customlog("          Check parameters stake_end_earliest and stake_end_latest. The points in question are:\n", level = 0)
      func_print_mb_points_df(data_massbal[ids_multiple, c("id", "start_date", "end_date", "x", "y", "z", "massbal")], run_params)
    }
  }
  
}
