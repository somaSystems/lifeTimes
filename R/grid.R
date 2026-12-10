# Time grid (SPEC section 2). Ported from lifeTimes 0.1.1 (lts_time_grid.R),
# including its three rounds of review fixes.

#' How each unit is placed on the time grid
#'
#' CCF lags are counted in time steps. `ccf_grid()` shows, for each unit, how
#' its observations were mapped onto steps, so that this can be checked before
#' (or after) computing profiles. The rules are in `docs/SPEC.md`, section 2:
#' one time step for the whole dataset (`time_step`, or inferred from the
#' gaps within units); each unit on its own grid from its own first time
#' point; missing frames inserted as `NA`.
#'
#' @param data a data frame, one row per unit per time point
#' @param unit column name(s) whose combination identifies a unit
#' @param time name of the time column (numeric, Date, POSIXct or difftime)
#' @param time_step the sampling interval in the units of `as.numeric(time)`
#'   (days for Date, seconds for POSIXct). `NULL` infers it.
#' @return a data frame with one row per unit: the unit columns, `n_obs`,
#'   `n_grid` (grid length), `step`, `status` (`exact`, `approx`, `irregular`
#'   or `single`), `inserted` (missing time points filled with `NA`),
#'   `max_dev` (largest deviation of a gap from a whole number of steps),
#'   `max_gap_steps`, and `typical_gap_steps` (about 1 if the unit is sampled
#'   at the time step).
#' @examples
#' g <- ccf_grid(rivers, unit = "key", time = "day")
#' table(g$status)
#' @export
ccf_grid <- function(data, unit, time, time_step = NULL) {
  chk <- lt_check_input(data, unit, time, NULL, character(0))
  g <- lt_grids(data, chk, time, character(0), time_step)
  s <- g$series
  out <- chk$units[unit]
  out$n_obs <- vapply(s, `[[`, integer(1), "n_obs")
  out$n_grid <- vapply(s, `[[`, integer(1), "n_grid")
  out$step <- g$step
  out$status <- vapply(s, `[[`, character(1), "status")
  out$inserted <- vapply(s, `[[`, integer(1), "inserted")
  out$max_dev <- vapply(s, `[[`, numeric(1), "max_dev")
  out$max_gap_steps <- vapply(s, `[[`, integer(1), "max_k")
  out$typical_gap_steps <- vapply(s, `[[`, numeric(1), "step_ratio")
  attr(out, "step_source") <- g$step_source
  out
}

#' Build every unit's series on the dataset time step (internal)
#' @return list(series = list per unit in chk$unit_keys order, step, step_source)
#' @noRd
lt_grids <- function(data, chk, time, vars, time_step = NULL, report = FALSE) {
  rows <- split(seq_len(nrow(data)), factor(chk$key, levels = chk$unit_keys))
  tn <- chk$tnum
  step_source <- "given"
  if (is.null(time_step)) {
    gaps <- unlist(lapply(rows, function(ix) diff(sort(tn[ix]))), use.names = FALSE)
    step <- lt_infer_step(gaps)
    step_source <- "inferred"
    if (!is.na(step) && step < 0.01 * stats::median(gaps[gaps > 0])) {
      stop("The inferred time step (", signif(step, 4), ") is implausibly small compared with the typical gap (",
           signif(stats::median(gaps[gaps > 0]), 4), "): are there near-duplicate time points? Set `time_step`.",
           call. = FALSE)
    }
  } else {
    if (!is.numeric(time_step) || length(time_step) != 1 || !is.finite(time_step) || time_step <= 0) {
      stop("`time_step` must be one positive number, in the units of as.numeric(time).", call. = FALSE)
    }
    step <- time_step
    gaps <- unlist(lapply(rows, function(ix) diff(sort(tn[ix]))), use.names = FALSE)
    if (length(gaps) && stats::median(gaps) < 0.5 * step) {
      warning("`time_step` (", step, ") is more than twice the median gap between time points (",
              signif(stats::median(gaps), 4), "). Is it in the units of as.numeric(time)?", call. = FALSE)
    }
  }
  vals <- as.matrix(data.frame(lapply(data[vars], as.numeric), check.names = FALSE))
  if (!length(vars)) vals <- matrix(numeric(0), nrow = nrow(data), ncol = 0)
  series <- lapply(rows, function(ix) lt_unit_series(vals[ix, , drop = FALSE], tn[ix], step))
  g <- list(series = series, step = step, step_source = step_source)
  if (report) lt_report_grids(g, chk)
  g
}

#' Infer one time step from within-unit gaps (internal)
#' @noRd
lt_infer_step <- function(gaps) {
  gaps <- gaps[is.finite(gaps) & gaps > 0]
  if (length(gaps) == 0) return(NA_real_)
  low <- stats::quantile(gaps, 0.1, names = FALSE)
  stats::median(gaps[gaps < 1.5 * low])
}

#' One unit's values sorted by time and placed on the grid (internal)
#' @noRd
lt_unit_series <- function(v, tt, step) {
  ord <- order(tt)
  v <- v[ord, , drop = FALSE]
  tt <- tt[ord]
  out <- list(values = v, status = "single", inserted = 0L, max_dev = 0, max_k = 1L, median_k = 1,
              step_ratio = NA_real_, n_obs = length(tt), n_grid = length(tt), t0 = if (length(tt)) tt[1] else NA_real_)
  if (length(tt) < 2 || is.na(step)) return(out)

  ratio <- diff(tt) / step
  k <- round(ratio)
  dev <- abs(ratio - k)
  tol <- max(1e-6, 1e3 * .Machine$double.eps * max(abs(tt)) / step) # scaled to the size of the time values
  out$max_dev <- max(dev)
  out$max_k <- as.integer(max(k))
  out$median_k <- stats::median(k)
  out$step_ratio <- stats::median(ratio / pmax(k, 1)) # ~1 if this unit is sampled at the dataset step

  n_grid <- 1 + sum(k)
  if (any(k < 1) || max(dev) > 0.25 || n_grid > 1e5) {
    out$status <- "irregular"
    return(out)
  }
  out$status <- if (max(dev) <= tol) "exact" else "approx"
  if (n_grid > length(tt)) {
    idx <- c(1L, 1L + cumsum(as.integer(k)))
    grid <- matrix(NA_real_, nrow = n_grid, ncol = ncol(v), dimnames = list(NULL, colnames(v)))
    grid[idx, ] <- v
    out$values <- grid
    out$inserted <- as.integer(n_grid - length(tt))
    out$n_grid <- as.integer(n_grid)
  }
  out
}

#' Messages and warnings about how unit grids were built (internal)
#' @noRd
lt_report_grids <- function(g, chk) {
  s <- g$series
  lab <- vapply(seq_along(s), function(i) lt_label(chk$units[i, chk$unit, drop = FALSE]),
                character(1))
  status <- vapply(s, `[[`, character(1), "status")
  inserted <- vapply(s, `[[`, integer(1), "inserted")
  max_k <- vapply(s, `[[`, integer(1), "max_k")
  some <- function(i) paste(utils::head(lab[i], 5), collapse = ", ")

  if (g$step_source == "inferred" && !is.na(g$step)) {
    message("Time step ", signif(g$step, 6), " (inferred from the data; set `time_step` to override). ",
            "See ccf_grid() for how each unit was placed.")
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
            "Check with ccf_grid(), or set `time_step`.", call. = FALSE)
  }
  if (any(status == "irregular")) {
    warning("Time points are not evenly spaced in ", sum(status == "irregular"), " unit(s) (e.g. ",
            some(status == "irregular"), "). For these units lags count observations in time order, ",
            "not time steps. See ccf_grid().", call. = FALSE)
  }
  step_ratio <- vapply(s, `[[`, numeric(1), "step_ratio")
  off <- !is.na(step_ratio) & abs(step_ratio - 1) > 0.05 & status != "irregular"
  if (any(off)) {
    warning(sum(off), " unit(s) are sampled at an interval more than 5% away from the time step ",
            signif(g$step, 6), " (e.g. ", some(off), ", typical gap ",
            paste(utils::head(signif(step_ratio[off] * g$step, 4), 3), collapse = ", "),
            "). Their lags are in steps of ", signif(g$step, 6), " only approximately. ",
            "Set `time_step`, or analyse these units separately.", call. = FALSE)
  }
  coarse <- vapply(s, `[[`, numeric(1), "median_k") >= 2 & status != "irregular"
  if (any(coarse)) {
    warning(sum(coarse), " unit(s) are typically observed only every 2 or more time steps (e.g. ",
            some(coarse), "): sampled at a different interval, or most frames missing. ",
            "Their lags are still in steps of ", signif(g$step, 6), ".", call. = FALSE)
  }
  invisible(NULL)
}
