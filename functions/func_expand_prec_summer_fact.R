###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to expand a single provided value for the           #
#                 summer precipitation multiplier into 12 monthly values, accounting for          #
#                 the hemisphere.                                                                 #
################################################################################################### 


# A single value is applied May-Sep (North) or Nov-Mar (South); 12 values are returned unchanged.
func_expand_prec_summer_fact <- function(val, north_south) {
  if (length(val) == 12) {
    return(val)
  }
  if (north_south == "North") {
    return(c(rep(1.0, 4), rep(val, 5), rep(1.0, 3)))
  } else {
    return(c(rep(val, 3), rep(1.0, 7), rep(val, 2)))
  }
}
