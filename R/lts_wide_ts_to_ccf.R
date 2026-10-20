#' lts_wide_ts_to_ccf
#'
#' Calculates one CCF per unit and variable pair. Each unit's series are taken
#' from the long input data, sorted by that unit's own time values and placed
#' on that unit's own time grid (see Details), then passed to `stats::ccf(y, x)`.
#' At lag k this estimates cor(y[t + k], x[t]); a peak at a positive lag means
#' x leads y.
#'
#' Details: for each unit the time step is the median gap between its time
#' points. If every gap is (within floating-point tolerance) a whole number of
#' steps, missing time points are inserted as NA, so one lag is one time step.
#' If every gap is within 10% of a whole number of steps (e.g. acquisition
#' jitter), the unit is treated as regular in the same way, with a message.
#' Otherwise a warning is given and lags count the unit's observations in time
#' order. Units are never aligned on each other's time points, so stage
#' positions acquired a few seconds apart do not interfere.
#'
#' When `lts_lagMax` is NULL, one lag.max is used for all units: the default of
#' `stats::ccf()` for the longest unit. Shorter units are padded with NA so that
#' every unit has the same lags; lags with no overlapping observations give NA
#' CCF values, which `lts_metaData_ccf_join()` removes with a message.
#'
#' @import magrittr
#' @importFrom magrittr "%>%"
#' @importFrom magrittr %>%
#' @param .lts_cast_ts unused; kept so existing calls of the form
#'   `lts_tsToWide(v) %>% lts_wide_ts_to_ccf(.lts_variables = v)` still work
#' @param .lts_variables output from lts_input()
#'
#' @return returns output of cross correlation functions
#'

lts_wide_ts_to_ccf <- function(.lts_cast_ts = NULL, .lts_variables = NULL) {

  #make default data if needed
  if(is.null(.lts_variables)){
    .lts_variables <- lts_defaultVariables
  }

  d <- .lts_variables$lts_data
  id_col <- .lts_variables$lts_uniqueID_colname
  time_col <- .lts_variables$lts_time
  cats <- .lts_variables$lts_compare_by
  .pairedComparisons <- lts_normalise_pairs(.lts_variables$lts_pariedComparisons) #canonical (y, x): ccf(y, x), positive lag = x leads y
  vars <- unique(unlist(.pairedComparisons, use.names = FALSE))

  #units in order of first appearance; labels "<id>_<cat1>[_<cat2>]" name the list elements, as before
  ids <- unique(as.character(d[[id_col]]))
  first_rows <- match(ids, as.character(d[[id_col]]))
  labels <- vapply(seq_along(ids), function(i) {
    paste(c(ids[i], vapply(cats, function(cc) as.character(d[[cc]][first_rows[i]]), character(1))), collapse = "_")
  }, character(1))

  #each unit's series, sorted and on its own time grid
  rows_by_unit <- split(seq_len(nrow(d)), factor(as.character(d[[id_col]]), levels = ids))
  series <- lapply(rows_by_unit, function(ix) lts_unit_series(d[ix, c(time_col, vars), drop = FALSE], time_col))
  lts_report_unit_grids(series)

  #one lag.max for all units
  n_max <- max(vapply(series, function(s) nrow(s$data), integer(1)))
  lts_lagMax <- .lts_variables$lts_lagMax #hotfix July 27 2022
  if (is.null(lts_lagMax)) lts_lagMax <- floor(10 * (log10(n_max) - log10(2))) #stats::ccf() default for the longest unit
  lts_lagMax <- max(0L, as.integer(min(lts_lagMax, n_max - 1L)))

  lts_ccf_list <- vector("list", length(ids) * length(.pairedComparisons)) #number of observation * number of comparisons per cell
  message("Calculating ", length(lts_ccf_list), " CCFs") #Jan2022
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

#' Pad a series with trailing NA to at least n values (does not change CCF values)
#' @noRd
lts_pad <- function(v, n) if (length(v) < n) c(v, rep(NA_real_, n - length(v))) else v

#' One unit's rows, sorted by time and placed on the unit's own time grid
#'
#' Internal. Returns list(data, step, status, inserted, max_dev) where status is
#' "regular" (gaps are whole numbers of steps within floating-point tolerance),
#' "approx" (within 10% of a step, e.g. jitter), "irregular" (lags count rows)
#' or "single" (fewer than two time points).
#' @noRd
lts_unit_series <- function(.unit, .time) {
  tt <- as.numeric(.unit[[.time]]) #Date / POSIXct / difftime become numbers
  .unit <- .unit[order(tt), , drop = FALSE]
  tt <- sort(tt)
  out <- list(data = .unit, step = NA_real_, status = "single", inserted = 0L, max_dev = 0)
  if (length(tt) < 2) return(out)

  gaps <- diff(tt)
  step <- stats::median(gaps)
  ratio <- gaps / step
  dev <- abs(ratio - round(ratio))
  tol <- max(1e-6, 1e3 * .Machine$double.eps * max(abs(tt)) / step) #scaled to the size of the time values
  out$step <- step
  out$max_dev <- max(dev)

  if (any(round(ratio) < 1) || max(dev) > 0.1) {
    out$status <- "irregular"
    return(out)
  }
  out$status <- if (max(dev) <= tol) "regular" else "approx"

  idx <- c(1L, 1L + cumsum(as.integer(round(ratio))))
  n_grid <- max(idx)
  if (n_grid > 10L * length(tt) + 10L) { #guard: a grid that is mostly NA means the step is not meaningful
    out$status <- "irregular"
    return(out)
  }
  if (n_grid > length(tt)) {
    grid <- .unit[rep(NA_integer_, n_grid), , drop = FALSE] #all-NA rows
    grid[idx, ] <- .unit
    grid_time <- tt[1] + step * (seq_len(n_grid) - 1)
    grid_time[idx] <- tt
    grid[[.time]] <- grid_time
    rownames(grid) <- NULL
    out$data <- grid
    out$inserted <- n_grid - length(tt)
  }
  out
}

#' Summarise how unit time grids were built (one message / warning each)
#' @noRd
lts_report_unit_grids <- function(.series) {
  status <- vapply(.series, `[[`, character(1), "status")
  inserted <- vapply(.series, `[[`, integer(1), "inserted")
  if (any(inserted > 0)) {
    message("Inserted ", sum(inserted), " missing time point(s) as NA in ", sum(inserted > 0),
            " unit(s), so that each lag is one time step.")
  }
  if (any(status == "approx")) {
    message(sum(status == "approx"), " unit(s) have time points within 10% of a regular step ",
            "(e.g. acquisition jitter) and were treated as regularly sampled.")
  }
  if (any(status == "irregular")) {
    warning("Time points are not evenly spaced in ", sum(status == "irregular"), " unit(s) (e.g. ",
            paste(utils::head(names(.series)[status == "irregular"], 5), collapse = ", "),
            "). For these units CCF lags count observations in time order, not time steps.",
            call. = FALSE)
  }
  steps <- vapply(.series, `[[`, numeric(1), "step")[status %in% c("regular", "approx")]
  if (length(steps) > 1 && (max(steps) - min(steps)) > 0.01 * stats::median(steps)) {
    distinct_steps <- sort(unique(signif(steps, 4)))
    warning("Units are sampled at different time steps (", paste(utils::head(distinct_steps, 5), collapse = ", "),
            if (length(distinct_steps) > 5) ", ..." else "",
            "). Each unit's lags are in its own time steps.", call. = FALSE)
  }
  invisible(NULL)
}
