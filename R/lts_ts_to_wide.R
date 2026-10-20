#' lts_ts_to_wide
#' @importFrom magrittr "%>%"
#' @importFrom magrittr %>%
#' @param .lts_variables user description of variables taken from "lts_input()", otherwise taken from built in default set of variables.
#' @return a list that includes time series data, and strings from user input that map variables in the time series data to input in lifeTimes functions. Eg. which column of dataframe is the unit of "time", which is the categorical variables, and which are the variables to compare when generating CCFs.
#'

lts_tsToWide <- function(.lts_variables = NULL) {

  if(is.null(.lts_variables)){
    print("Enter variables in lts_tsToWide internal function")
  }

  variablesToCompare <- unique(unlist(.lts_variables$lts_pariedComparisons, use.names = FALSE))

  melt_ts <- .lts_variables$lts_data %>% tidyr::pivot_longer(
    cols = tidyr::all_of(variablesToCompare),
    names_to = "melted_var",
    values_to ="melted_measures"
  )

  #This is already the final set of comparisons to make ()
  #cast using feature and observational unit (this includes)
  lts_cast_ts <- melt_ts %>% tidyr::pivot_wider(
    id_cols = c(.lts_variables$lts_time), #timepoint uniquely identifies each observation (i.e each row)
    names_from = c(.lts_variables$lts_uniqueID_colname,
                   .lts_variables$lts_compare_by,
                   melted_var),
    names_sep = "/",
    values_from = melted_measures
  ) # this gives a dataframe with nested lists of time series
  # cast_ts

  # pivot_wider() orders rows by first appearance of each time value, not by
  # time. Sort, then put the rows on a regular grid so that one row = one time step.
  lts_cast_ts <- lts_regular_time_grid(lts_cast_ts, .lts_variables$lts_time)

  return(lts_cast_ts)
}

#' Sort a wide time table and fill missing time points with NA rows
#'
#' Internal. Rows are sorted by time. If every gap between consecutive time
#' points is a whole multiple of the smallest gap, missing time points are
#' inserted as NA rows, so a lag of 1 is always one time step. Otherwise a
#' warning is given: lags then count rows of the sorted table, not time steps.
#'
#' @param .wide wide table from `lts_tsToWide()`
#' @param .time name of the time column
#' @return the sorted (and possibly completed) table
#' @keywords internal
#' @noRd
lts_regular_time_grid <- function(.wide, .time) {
  .wide <- .wide[order(.wide[[.time]]), , drop = FALSE]
  tt <- .wide[[.time]]
  if (length(tt) < 2) return(.wide)

  step <- min(diff(tt))
  ratio <- diff(tt) / step
  if (any(abs(ratio - round(ratio)) > 1e-6)) {
    warning("Time points are not evenly spaced (gaps are not multiples of a common step). ",
            "CCF lags count rows of the sorted time table, not time steps.", call. = FALSE)
    return(.wide)
  }
  if (all(round(ratio) == 1)) return(.wide)

  idx <- round((tt - tt[1]) / step) + 1
  n_grid <- max(idx)
  out <- .wide[rep(NA_integer_, n_grid), , drop = FALSE] #all-NA rows
  out[idx, ] <- .wide
  grid_time <- tt[1] + step * (seq_len(n_grid) - 1)
  grid_time[idx] <- tt #keep the original time values exactly
  out[[.time]] <- grid_time
  message("Inserted ", n_grid - length(tt), " missing time point(s) as NA so that lags are in steps of ", step, ".")
  out
}
