###################################################################################################
# Author:         Enrico Mattea (@unifr.ch)                                                       #
# Description:    this program models the distributed mass balance of a glacier at daily          #
#                 resolution, optimizing model parameters towards the best fit with point         #
#                 mass balance measurements.                                                      #
#                 This file contains the code to check whether a parameter is NA and fail in      #
#                 a graceful, informative and consistent way if that's the case.                  #
###################################################################################################


# param_name is a character string with either a variable name (e.g. "end_date_max")
# or any R expression (e.g. "run_params$stakes_unknown_latest_start"); it is
# evaluated in the environment of the calling function.
# If param_prev is supplied, this assertion fires only if param_prev was not NA.
# This enables checking parameters which are allowed to be NA (meaning "use default"):
# the check fires only if a conversion to final form (e.g. through as.Date())
# turned a non-NA input into NA. In that case the original value is also printed.
func_assert_na_param <- function(param_name,
                                 params_to_check = character(0),
                                 year = integer(0),
                                 param_prev) {
  
  prev_given <- !missing(param_prev)
  
  if ((length(param_name) != 1) || (prev_given && (length(param_prev) != 1))) {
    func_customlog("Function func_assert_na_param() called with wrong item count for argument param_name or param_prev.", level = 2)
    func_customlog("        Please report this to the developers.", level = 0)
    func_stop()
  }
  
  param_val <- eval(str2lang(param_name), envir = parent.frame())
  
  # A single value is required (also because && below errors on length > 1 in R >= 4.3).
  if (length(param_val) != 1) {
    func_customlog("Function func_assert_na_param() called on ", param_name, " which does not have exactly one value.", level = 2)
    func_customlog("        Please report this to the developers.", level = 0)
    func_stop()
  }
  
  if (is.na(param_val) && (!prev_given || !is.na(param_prev))) {
    
    # Assemble main error message.
    msg_year   <- ""
    param_word <- "Value of"
    if (length(year) == 1) {
      msg_year   <- paste0("Year ", year, ": ")
      param_word <- "value of" # Not capitalized in case there is the "Year XXXX: " prefix.
    }
    if (prev_given) {
      msg_main <- paste0(msg_year, param_word, " ", param_name, " could not be interpreted (value provided: \"", param_prev, "\").")
    } else {
      msg_main <- paste0(msg_year, param_word, " ", param_name, " is NA.")
    }
    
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
