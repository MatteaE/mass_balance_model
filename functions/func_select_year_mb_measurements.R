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



# period_sel is either "annual" or "winter".
# Only used to enforce the additional constraint of winter stakes
# (no end date after end of the current hydrological year).

func_select_year_mb_measurements <- function(data_massbal,
                                             year,
                                             run_params,
                                             period_sel) {
  
  # Convert the given acceptable time bounds from MM/DD to an actual date,
  # which can be either YYYY or YYYY-1 depending on the month and the location
  # (Northern or Southern).
  end_earliest_month <- as.integer(unlist(strsplit(run_params$stake_end_earliest, "/", fixed = TRUE))[1])
  end_latest_month   <- as.integer(unlist(strsplit(run_params$stake_end_latest, "/", fixed = TRUE))[1])
  
  
  # In the Northern Hemisphere, stake_end_earliest with month
  # in [10,12] is interpreted as YYYY-1, else YYYY.
  # stake_end_latest is always interpreted as YYYY.
  
  # This gives access to all use cases:
  # a stake_end_earliest of 10/01 includes all stakes which
  # end at the very start of the hydrological year, i.e.
  # fully inclusive (any stakes ending earlier than that contribute
  # nothing to the hydrological-year mass balance, so they do not
  # belong to the current year). A stake_end_earliest of 09/30 excludes
  # all stakes which end during the current hydrological year, i.e.
  # fully exclusive. All dates in between can be used for stake_end_earliest.
  # For stake_end_latest, surveys can actually take place after the end of
  # the hydrological year (e.g. in October). So, the allowed range for
  # stake_end_latest is between (start of hydro year + 3 months) and
  # (end of hydro year + 3 months).
  if (run_params$north_south == "North") {
    if (end_earliest_month %in% 10:12) {
      end_earliest_year <- year-1
    } else {
      end_earliest_year <- year
    }
    end_latest_year <- year
    
    # In the Southern Hemisphere, stake_end_earliest with month
    # in [4,12] is interpreted as YYYY-1, else YYYY.
    # stake_end_latest with month in [7,12] is interpreted as
    # YYYY-1, else YYYY.
    # Everything is the same as in the Northern Hemisphere, but
    # earlier by 6 calendar months.
  } else {
    if (end_earliest_month %in% 4:12) {
      end_earliest_year <- year-1
    } else {
      end_earliest_year <- year
    }
    if (end_latest_month %in% 7:12) {
      end_latest_year <- year-1
    } else {
      end_latest_year <- year
    }
  }
  
  
  # For winter measurements, cap the end date at the end of the hydrological
  # year (stake_end_latest may be later, to allow late annual surveys).
  # Strange "winter" measurements ending after the hydrological year are therefore not
  # assigned to year YYYY (and, with the default stake_end_earliest, not to YYYY+1 either).
  end_date_max <- as.Date(paste0(end_latest_year, "/", run_params$stake_end_latest), format = "%Y/%m/%d")
  if (period_sel == "winter") {
    end_date_max <- min(end_date_max, as.Date(paste0(year, "/", run_params$hydro_end_mmdd), format = "%Y/%m/%d"))
  }
  end_date_min <- as.Date(paste0(end_earliest_year, "/", run_params$stake_end_earliest), format = "%Y/%m/%d")
  
  func_assert_na_param("end_date_max",
                       params_to_check = c("stake_end_latest"),
                       year = year)
  func_assert_na_param("end_date_min",
                       params_to_check = c("stake_end_earliest"),
                       year = year)
  
  
  # Make a sequence of allowed observation-end dates and check which measurements belong to it.
  end_dates_allowed <- seq.Date(end_date_min,
                                end_date_max,
                                "1 day")
  
  ids_year <- which(data_massbal$end_date %in% end_dates_allowed)
  
  
  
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
