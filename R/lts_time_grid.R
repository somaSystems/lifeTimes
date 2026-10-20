#' How each unit's series is placed on a regular time grid
#'
#' CCF lags are counted in time steps. `lts_time_grid()` shows, for each unit,
#' how its observations were mapped onto steps before the CCF was computed, so
#' that this can be checked.
#'
#' The time step is `.timeStep` from `lts_input()` / `lts_in()` if given (in the
#' units of `as.numeric(time)`: days for Date, seconds for POSIXct). Otherwise
#' one step is inferred for the whole dataset from the gaps between consecutive
#' time points within units: the median of the gaps that are shorter than 1.5
#' times the 10th percentile of all gaps (i.e. the single-step gaps). Each unit
#' keeps its own start time, so units acquired at offset times (e.g. stage
#' positions a few seconds apart) are not aligned on each other.
#'
#' Within a unit, each gap is assigned k = round(gap / step) steps, and the
#' k - 1 missing time points are filled with NA. Status per unit:
#' \describe{
#'   \item{exact}{every gap is a whole number of steps (floating-point tolerance)}
#'   \item{approx}{every gap is within 0.25 of a whole number of steps
#'     (e.g. acquisition jitter). If such a unit also has gaps of two or more
#'     steps, frames after the gap are placed by rounding, and a warning is given.}
#'   \item{irregular}{some gap is further than 0.25 from a whole number of
#'     steps, or the grid would exceed 1e5 points: no grid is built and lags
#'     count the unit's observations in time order (with a warning)}
#'   \item{single}{one time point}
#' }
#' No rule can tell a change of sampling interval to an exact multiple (e.g. 5
#' to 10 min) from the loss of every other frame. If that matters, set
#' `.timeStep` and check this table.
#'
#' @param .lts_variables output of `lts_input()`, or the `lts_variables`
#'   element of the output of `lts_in()`
#' @return a data frame with one row per unit: ID, number of observations,
#'   grid length, time step, status, number of inserted (NA) time points, largest
#'   deviation of a gap from a whole number of steps, the largest gap in steps, and
#'   the unit's typical single-step gap as a multiple of the time step (about 1 if
#'   the unit is sampled at the time step; a warning is given beyond 5\%)
#' @export
lts_time_grid <- function(.lts_variables) {
  g <- lts_unit_grids(.lts_variables)
  data.frame(
    id = names(g$series),
    n_obs = vapply(g$series, `[[`, integer(1), "n_obs"),
    n_grid = vapply(g$series, function(s) nrow(s$data), integer(1)),
    step = g$step,
    status = vapply(g$series, `[[`, character(1), "status"),
    inserted = vapply(g$series, `[[`, integer(1), "inserted"),
    max_dev = vapply(g$series, `[[`, numeric(1), "max_dev"),
    max_gap_steps = vapply(g$series, `[[`, integer(1), "max_k"),
    typical_gap_steps = vapply(g$series, `[[`, numeric(1), "step_ratio"),
    row.names = NULL, stringsAsFactors = FALSE
  ) -> out
  names(out)[1] <- .lts_variables$lts_uniqueID_colname
  attr(out, "step_source") <- g$step_source
  out
}

#' Build every unit's series on the common time step (internal)
#' @return list(series = named list per unit, step, step_source, ids, labels)
#' @noRd
lts_unit_grids <- function(.lts_variables) {
  d <- .lts_variables$lts_data
  id_col <- .lts_variables$lts_uniqueID_colname
  time_col <- .lts_variables$lts_time
  cats <- .lts_variables$lts_compare_by
  vars <- unique(unlist(lts_normalise_pairs(.lts_variables$lts_pariedComparisons), use.names = FALSE))

  ids <- unique(as.character(d[[id_col]]))
  first_rows <- match(ids, as.character(d[[id_col]]))
  labels <- vapply(seq_along(ids), function(i) {
    paste(c(ids[i], vapply(cats, function(cc) as.character(d[[cc]][first_rows[i]]), character(1))), collapse = "_")
  }, character(1))

  rows_by_unit <- split(seq_len(nrow(d)), factor(as.character(d[[id_col]]), levels = ids))
  tnum <- as.numeric(d[[time_col]]) #Date / POSIXct / difftime become numbers

  step <- .lts_variables$lts_timeStep
  step_source <- "given"
  if (is.null(step)) {
    gaps <- unlist(lapply(rows_by_unit, function(ix) diff(sort(tnum[ix]))), use.names = FALSE)
    step <- lts_infer_step(gaps)
    step_source <- "inferred"
    if (!is.na(step) && step < 0.01 * stats::median(gaps[gaps > 0])) {
      stop("The inferred time step (", signif(step, 4), ") is implausibly small compared with the typical gap (",
           signif(stats::median(gaps[gaps > 0]), 4), "): are there near-duplicate time points? Set `.timeStep`.",
           call. = FALSE)
    }
  }

  series <- lapply(rows_by_unit, function(ix) lts_unit_series(d[ix, c(time_col, vars), drop = FALSE], tnum[ix], step))
  list(series = series, step = step, step_source = step_source, ids = ids, labels = labels)
}

#' Infer one time step from within-unit gaps (internal)
#' @noRd
lts_infer_step <- function(.gaps) {
  .gaps <- .gaps[is.finite(.gaps) & .gaps > 0]
  if (length(.gaps) == 0) return(NA_real_)
  low <- stats::quantile(.gaps, 0.1, names = FALSE)
  stats::median(.gaps[.gaps < 1.5 * low])
}

#' One unit's rows, sorted by time and placed on the time grid (internal)
#' @noRd
lts_unit_series <- function(.unit, .tnum, .step) {
  ord <- order(.tnum)
  .unit <- .unit[ord, , drop = FALSE]
  tt <- .tnum[ord]
  rownames(.unit) <- NULL
  out <- list(data = .unit, status = "single", inserted = 0L, max_dev = 0, max_k = 1L, median_k = 1,
              step_ratio = NA_real_, n_obs = length(tt))
  if (length(tt) < 2 || is.na(.step)) return(out)

  ratio <- diff(tt) / .step
  k <- round(ratio)
  dev <- abs(ratio - k)
  tol <- max(1e-6, 1e3 * .Machine$double.eps * max(abs(tt)) / .step) #scaled to the size of the time values
  out$max_dev <- max(dev)
  out$max_k <- as.integer(max(k))
  out$median_k <- stats::median(k)
  out$step_ratio <- stats::median(ratio / pmax(k, 1)) #~1 if this unit is sampled at the dataset step

  n_grid <- 1 + sum(k)
  if (any(k < 1) || max(dev) > 0.25 || n_grid > 1e5) {
    out$status <- "irregular"
    return(out)
  }
  out$status <- if (max(dev) <= tol) "exact" else "approx"
  if (n_grid > length(tt)) {
    idx <- c(1L, 1L + cumsum(as.integer(k)))
    grid <- .unit[rep(NA_integer_, n_grid), , drop = FALSE] #all-NA rows
    grid[idx, ] <- .unit
    rownames(grid) <- NULL
    out$data <- grid
    out$inserted <- as.integer(n_grid - length(tt))
  }
  out
}

#' Messages and warnings about how unit grids were built (internal)
#' @noRd
lts_report_unit_grids <- function(.grids) {
  s <- .grids$series
  status <- vapply(s, `[[`, character(1), "status")
  inserted <- vapply(s, `[[`, integer(1), "inserted")
  max_k <- vapply(s, `[[`, integer(1), "max_k")
  some <- function(i) paste(utils::head(names(s)[i], 5), collapse = ", ")

  if (.grids$step_source == "inferred" && !is.na(.grids$step)) {
    message("Time step ", signif(.grids$step, 6), " (inferred from the data; set `.timeStep` to override). ",
            "See lts_time_grid() for how each unit was placed.")
  }
  if (any(inserted > 0)) {
    message("Inserted ", sum(inserted), " missing time point(s) as NA in ", sum(inserted > 0),
            " unit(s), so that each lag is one time step.")
  }
  rounded <- status == "approx" & max_k >= 2
  if (any(status == "approx" & !rounded)) {
    message(sum(status == "approx" & !rounded), " unit(s) have time points within 0.25 of a step ",
            "(e.g. acquisition jitter) and were treated as regularly sampled.")
  }
  if (any(rounded)) {
    warning(sum(rounded), " unit(s) have irregular time points and gaps of two or more steps (e.g. ",
            some(rounded), "); frames after those gaps were placed by rounding to the time step. ",
            "Check with lts_time_grid(), or set `.timeStep`.", call. = FALSE)
  }
  if (any(status == "irregular")) {
    warning("Time points are not evenly spaced in ", sum(status == "irregular"), " unit(s) (e.g. ",
            some(status == "irregular"), "). For these units CCF lags count observations in time order, ",
            "not time steps. See lts_time_grid().", call. = FALSE)
  }
  #a unit whose gaps are consistently off the step (not jitter around it) is sampled at a different interval
  step_ratio <- vapply(s, `[[`, numeric(1), "step_ratio")
  off <- !is.na(step_ratio) & abs(step_ratio - 1) > 0.05 & status != "irregular"
  if (any(off)) {
    warning(sum(off), " unit(s) are sampled at an interval more than 5% away from the time step ",
            signif(.grids$step, 6), " (e.g. ", some(off), ", typical gap ",
            paste(utils::head(signif(step_ratio[off] * .grids$step, 4), 3), collapse = ", "),
            "). Their lags are in steps of ", signif(.grids$step, 6), " only approximately. ",
            "Set `.timeStep`, or analyse these units separately.", call. = FALSE)
  }
  #a unit whose typical gap is 2+ steps is sampled every k-th step (or lost most frames)
  coarse <- vapply(s, `[[`, numeric(1), "median_k") >= 2 & status != "irregular"
  if (any(coarse)) {
    warning(sum(coarse), " unit(s) are typically observed only every 2 or more time steps (e.g. ",
            some(coarse), "): sampled at a different interval, or most frames missing. ",
            "Their lags are still in steps of ", signif(.grids$step, 6), ".", call. = FALSE)
  }
  invisible(NULL)
}
