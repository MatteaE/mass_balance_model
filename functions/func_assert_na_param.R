###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to check whether a parameter is NA and fail in      #
#                 a graceful, informative and consistent way if that's the case.                  #
###################################################################################################


func_assert_na_param <- function(param_name,
                                 params_to_check = character(0),
                                 year = integer(0)) {
  
  param_val <- get(param_name, pos = parent.frame())
  
  if (is.na(param_val)) {
    
    # Assemble main error message.
    msg_year <- ""
    param_word <- "Parameter"
    if (length(year) == 1) {
      msg_year <- paste0("Year ", year, ": ")
      param_word <- "parameter" # Not capitalized in case there is the "Year XXXX: " prefix.
    }
    msg_main <- paste0(msg_year, param_word, " ", param_name, " is NA.")
    
    # Assemble message with further info on which parameters to check.
    msg_info <- "        Please check it."
    if (length(params_to_check) > 0) {
      param_word <- "parameter"
      if (length(params_to_check) > 1) {
        param_word <- "parameters"
      }
      msg_info <- paste0("        Please check ", param_word, " ", paste0(params_to_check, collapse = " and "), ".")
    }
    
    
    func_customlog(msg_main, level = 2)
    func_customlog(msg_info, level = 0)
    func_stop()
    
  } # End if parameter value is NA
  
}
