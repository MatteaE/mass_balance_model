###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to check whether a parameter is NA and fail in      #
#                 a graceful, informative and consistent way if that's the case.                  #
###################################################################################################


# If param_prev is supplied, this assertion fires only if param_prev was not NA.
# This enables checking the NA status of parameters which are allowed to be NA
# (e.g. to signal default values before North/South is known).
# That is, this check fires if a conversion to final form (e.g. through as.Date())
# turned a non-NA something into an NA.
# param_prev = 0 is a non-NA default so that if it is not supplied the check will fire by default.

func_assert_na_param <- function(param_name,
                                 params_to_check = character(0),
                                 year = integer(0),
                                 param_prev = 0) {
  
  if (length(param_name) != 1) {
    func_customlog("Function func_assert_na_param() called with wrong item count for argument param_name.", level = 2)
    func_customlog("        Please report this to the developers.", level = 0)
    func_stop()
  }
  
  if (length(param_prev) != 1) {
    func_customlog("Function func_assert_na_param() called with wrong item count for argument param_prev", level = 2)
    func_customlog("        Please report this to the developers.", level = 0)
    func_stop()
  }
  
  param_val <- get(param_name, pos = parent.frame())
  
  if (is.na(param_val) && !is.na(param_prev)) {
    
    # Assemble main error message.
    msg_year <- ""
    param_word <- "Value of"
    if (length(year) == 1) {
      msg_year <- paste0("Year ", year, ": ")
      param_word <- "value of" # Not capitalized in case there is the "Year XXXX: " prefix.
    }
    msg_main <- paste0(msg_year, param_word, " ", param_name, " is NA.")
    
    # Assemble message with further info on which parameters/values to check.
    msg_info <- "        Please check it."
    if (length(params_to_check) > 0) {
      msg_info <- paste0("        Please check value of ", paste0(params_to_check, collapse = " and "), ".")
    }
    
    func_customlog(msg_main, level = 2)
    func_customlog(msg_info, level = 0)
    func_stop()
    
  } # End if parameter value is NA
  
}
