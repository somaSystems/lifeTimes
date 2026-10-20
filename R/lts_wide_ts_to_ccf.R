#' lts_wide_ts_to_ccf
#'
#' Calculates one CCF per unit and variable pair. Each unit's series are taken
#' from the long input data, sorted by that unit's own time values and placed
#' on a regular grid of time steps (see `lts_time_grid()`), then passed to
#' `stats::ccf(y, x)`. At lag k this estimates cor(y[t + k], x[t]); a peak at a
#' positive lag means x leads y. Units are never aligned on each other's time
#' points.
#'
#' When `lts_lagMax` is NULL, one lag.max is used for all units: the
#' `stats::ccf()` default for the median number of observations per unit. For
#' features that will be compared across datasets (e.g. in a classifier), set
#' `.lagMax` explicitly so that it does not depend on which units are included.
#' Units shorter than lag.max are padded with NA so that every unit has the same
#' lags; lags with no overlapping observations give NA CCF values, which
#' `lts_metaData_ccf_join()` removes with a message. Lags with fewer than five
#' paired observations are set to NA as well. A default lag.max from the median
#' unit gives a warning when unit lengths differ by more than 4x.
#'
#' @import magrittr
#' @importFrom magrittr "%>%"
#' @importFrom magrittr %>%
#' @param .lts_cast_ts unused; kept so that existing calls passing the output
#'   of `lts_tsToWide()` as the first argument still work
#' @param .lts_variables output from lts_input()
#'
#' @return returns output of cross correlation functions
#'

lts_wide_ts_to_ccf <- function(.lts_cast_ts = NULL, .lts_variables = NULL) {

  #make default data if needed
  if(is.null(.lts_variables)){
    .lts_variables <- lts_defaultVariables
  }

  .pairedComparisons <- lts_normalise_pairs(.lts_variables$lts_pariedComparisons) #canonical (y, x): ccf(y, x), positive lag = x leads y

  grids <- lts_unit_grids(.lts_variables) #each unit on its own grid of time steps
  lts_report_unit_grids(grids)
  series <- grids$series
  ids <- grids$ids
  labels <- grids$labels

  n_obs <- vapply(series, `[[`, integer(1), "n_obs")
  if (max(n_obs) < 3) {
    stop("Every unit has fewer than 3 time points; CCFs cannot be estimated.", call. = FALSE)
  }
  n_grid_max <- max(vapply(series, function(s) nrow(s$data), integer(1)))

  #one lag.max for all units
  lts_lagMax <- .lts_variables$lts_lagMax #hotfix July 27 2022
  if (is.null(lts_lagMax)) {
    lts_lagMax <- floor(10 * (log10(stats::median(n_obs)) - log10(2))) #stats::ccf() default, median unit
    if (max(n_obs) > 4 * stats::median(n_obs)) {
      warning("Unit lengths differ widely (median ", stats::median(n_obs), ", longest ", max(n_obs),
              " observations). The default lag.max of ", lts_lagMax, " steps comes from the median unit ",
              "and may cut off longer units' peaks; set `.lagMax`.", call. = FALSE)
    }
  }
  lts_lagMax <- max(0L, as.integer(min(lts_lagMax, n_grid_max - 1L)))

  lts_ccf_list <- vector("list", length(ids) * length(.pairedComparisons)) #number of observation * number of comparisons per cell
  message("Calculating ", length(lts_ccf_list), " CCFs with lags -", lts_lagMax, " to ", lts_lagMax, " time steps") #Jan2022
  element <- 1
  for(keyIndex in seq_along(ids)){
    key_name <- labels[keyIndex]
    .key_num <- ids[keyIndex]
    s <- series[[keyIndex]]$data

    for(pairIndex in seq_along(.pairedComparisons)){
      pair <- .pairedComparisons[[pairIndex]]
      chosenObs_y <- lts_pad(as.numeric(s[[pair$y]]), lts_lagMax + 1L) # pair y
      chosenObs_x <- lts_pad(as.numeric(s[[pair$x]]), lts_lagMax + 1L) # pair x

      instanceOfCCF <- stats::ccf(chosenObs_y, chosenObs_x, plot = FALSE, na.action = na.pass, lag.max = lts_lagMax) #calculate CCF for chosen pairing
      anCCF_ACF <- instanceOfCCF$acf #current CCF_correlation values
      anCCF_ACF[lts_pairs_per_lag(chosenObs_y, chosenObs_x, instanceOfCCF$lag) < 5] <- NA #fewer than 5 paired observations at that lag
      anCCF_LAG <- instanceOfCCF$lag #current CCF set of lags
      an_CCF_ObjectID <- rep(.key_num, length(instanceOfCCF$lag)) # Object ID for current CCF
      an_CCF_Feature <-  rep(paste(pair$y,"\n","versus","\n",pair$x, sep=" "), length(instanceOfCCF$lag)) # Feature name for current CCF

      instanceOfCCF_Object_output <- list(theCCF = anCCF_ACF ,
                                          theLAG = anCCF_LAG,
                                          lts_uniqueID_colname = an_CCF_ObjectID, #this creates literal names
                                          theFeature = as.factor(an_CCF_Feature)) # Bind these together as a "row" of a dataframe

      lts_ccf_list[[element]] <- instanceOfCCF_Object_output # add current output to main dataframe
      names(lts_ccf_list)[element] <- key_name
      element <- element+1
    }
  }
  message("finished calculating CCFs: ccf(y, x) at lag k = cor(y[t+k], x[t]); positive lag means x leads y")
  return(lts_ccf_list)
}

#' Number of (y[t+k], x[t]) pairs with both values observed, for each lag k (internal)
#' @noRd
lts_pairs_per_lag <- function(y, x, lags) {
  n <- length(y)
  vapply(as.integer(lags), function(k) {
    if (abs(k) >= n) return(0L)
    if (k >= 0) sum(!is.na(y[(1 + k):n]) & !is.na(x[1:(n - k)])) else sum(!is.na(y[1:(n + k)]) & !is.na(x[(1 - k):n]))
  }, integer(1))
}

#' Pad a series with trailing NA to at least n values (does not change CCF values)
#' @noRd
lts_pad <- function(v, n) if (length(v) < n) c(v, rep(NA_real_, n - length(v))) else v
