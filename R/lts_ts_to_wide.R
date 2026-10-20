#' lts_ts_to_wide
#'
#' Reshapes the input to one row per time value and one column per
#' unit x variable ("<id>/<category 1>[/<category 2>]/<variable>"), sorted by
#' time. This table is for inspection only: from 0.1.1 the CCFs are computed
#' from each unit's own series (see `lts_wide_ts_to_ccf()`), not from this
#' shared table, so units sampled at different time points do not interfere.
#'
#' @importFrom magrittr "%>%"
#' @importFrom magrittr %>%
#' @param .lts_variables user description of variables taken from "lts_input()", otherwise taken from built in default set of variables.
#' @return a wide data frame, sorted by time
#'

lts_tsToWide <- function(.lts_variables = NULL) {

  if(is.null(.lts_variables)){
    stop("Enter the output of lts_input().", call. = FALSE)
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

  # pivot_wider() orders rows by first appearance of each time value; sort by time
  lts_cast_ts <- lts_cast_ts[order(lts_cast_ts[[.lts_variables$lts_time]]), , drop = FALSE]

  return(lts_cast_ts)
}
