# Cross-correlation profiles (SPEC sections 4 and 5)

#' Cross-correlation profiles per unit and pair
#'
#' For every unit and every pair `y ~ x`, places the unit on a time grid
#' (see [ccf_grid()]) and computes r(k) = cor(y(t + k), x(t)) for
#' k = -`lag_max`..`lag_max`. **A peak at k > 0 means x leads y.**
#' Definitions are in `docs/SPEC.md`.
#'
#' @inheritParams ccf_grid
#' @param pairs a formula `y ~ x`, a string `"y ~ x"`, or a list of these.
#'   Each side is one numeric or logical column.
#' @param groups columns that describe each unit (treatment, replicate, ...);
#'   they must be constant within a unit and are carried to the output.
#' @param lag_max the largest lag, in time steps, for the whole dataset.
#'   `NULL` uses the `stats::ccf()` default for the median unit.
#' @param method `"pearson"` (default): Pearson correlation of the complete
#'   pairs at each lag, NA with fewer than `min_obs`. `"ccf"`: exactly
#'   `stats::ccf(y, x, na.action = na.pass)`, as in lifeTimes 0.1.
#' @param transform `"none"`, `"detrend"` (remove a least-squares line per
#'   unit and variable) or `"diff"` (first differences on the grid).
#' @param prewhiten `FALSE` (default), `TRUE` or a whole number. Removes the
#'   autocorrelation of x before correlating: an autoregressive model is
#'   fitted to x in each (unit, pair), by Yule-Walker with the order chosen by
#'   AIC (`TRUE`, up to 10) or fixed (a number), and the same filter is applied
#'   to x and to y. Without it, a persistent x (rain in wet spells) gives
#'   correlation at negative lags and widens peaks. Applied after `transform`.
#' @param remove_shared `NULL` (default) or column(s) defining strata of
#'   units that share an environment (e.g. `"well"`), constant within units.
#'   Removes the shared component before correlating: for each stratum,
#'   variable and time point, the mean of the *other* units of the stratum
#'   observed then (leave-one-out) is computed on the real time axis; each
#'   unit's series is regressed on it (with an intercept, so each unit has its
#'   own response size) and the residual is kept. Applied after `transform`
#'   and before `prewhiten`. Units in strata of fewer than 3 units get NA
#'   series, with a warning. The size of the shared part is kept: see Value.
#' @param min_obs a (unit, pair) with fewer time points where both variables
#'   are present is dropped, with a warning. Also the minimum number of
#'   complete pairs for a lag to have a Pearson r, and to be eligible as the
#'   peak in [ccf_features()].
#' @return a data frame of class `ccf_profiles`, one row per (unit, pair,
#'   lag): the unit and group columns, `pair`, `y`, `x`, `lag`, `lag_time`,
#'   `r` and `n` (complete pairs at that lag). With `remove_shared`, the
#'   attribute `shared` holds, per unit and variable, `shared_r2` (share of the
#'   series' variance explained by the leave-one-out stratum mean) and
#'   `shared_beta` (the unit's response to it), and `shared_coupling` holds,
#'   per (unit, pair), `raw_r0` and `raw_peak_r` computed without removal;
#'   [ccf_features()] joins both in.
#' @examples
#' p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
#'                   groups = c("catchment", "season"), lag_max = 10)
#' head(p)
#' @export
ccf_profiles <- function(data, pairs, unit, time, groups = NULL, lag_max = NULL,
                         method = c("pearson", "ccf"), transform = c("none", "detrend", "diff"),
                         time_step = NULL, min_obs = 10, prewhiten = FALSE, remove_shared = NULL) {
  method <- match.arg(method)
  transform <- match.arg(transform)
  prewhiten <- lt_check_prewhiten(prewhiten)
  remove_shared <- lt_check_remove_shared(remove_shared, data)
  groups <- if (is.null(remove_shared)) groups else unique(c(groups, remove_shared))
  prep <- lt_prepare(data, pairs, unit, time, groups, time_step, transform, min_obs, remove_shared = remove_shared)
  L <- lt_lag_max(lag_max, prep$n_grid, prep$min_obs)
  out <- lt_profiles_from(prep, L, method, prewhiten)
  attr(out, "lag_max") <- L
  if (!is.null(remove_shared)) {
    raw_prep <- prep
    raw_prep$series <- prep$series_raw
    raw_prep$keep <- prep$keep_raw
    rf <- ccf_features(lt_profiles_from(raw_prep, L, method, prewhiten))
    attr(out, "shared") <- prep$shared
    attr(out, "shared_coupling") <- data.frame(rf[, c(unit, "pair")], raw_r0 = rf$r0, raw_peak_r = rf$peak_r)
  }
  out
}

#' Checks, grids, transforms and min_obs, shared by profiles and the null
#' @noRd
lt_prepare <- function(data, pairs, unit, time, groups, time_step, transform, min_obs, quiet = FALSE,
                       remove_shared = NULL) {
  if (!is.numeric(min_obs) || length(min_obs) != 1 || !is.finite(min_obs) || min_obs < 5) {
    stop("`min_obs` must be one number of at least 5.", call. = FALSE)
  }
  pr <- lt_parse_pairs(pairs, data)
  vars <- unique(c(pr$y, pr$x))
  chk <- lt_check_input(data, unit, time, groups, vars)
  g <- lt_grids(data, chk, time, vars, time_step, report = !quiet)
  raw <- lapply(g$series, `[[`, "values")
  tr <- lapply(raw, function(m) {
    out <- vapply(vars, function(v) lt_transform(m[, v], transform), numeric(max(0, nrow(m) - (transform == "diff"))))
    matrix(out, ncol = length(vars), dimnames = list(NULL, vars))
  })
  if (transform == "none" && !quiet) lt_trend_warning(tr)
  ok_pairs <- function(series) {
    k <- vapply(seq_len(nrow(pr)), function(j) {
      vapply(series, function(m) sum(!is.na(m[, pr$y[j]]) & !is.na(m[, pr$x[j]])), integer(1)) >= min_obs
    }, logical(length(series)))
    matrix(k, nrow = length(series))
  }
  tr_raw <- tr
  shared <- NULL
  start <- NULL
  if (!is.null(remove_shared)) {
    t0 <- vapply(g$series, `[[`, numeric(1), "t0")
    start <- round((t0 - min(t0)) / g$step)
    rs <- lt_remove_shared(tr, chk$units, remove_shared, start, vars, quiet = quiet)
    tr <- rs$series
    shared <- cbind(chk$units[rs$table$.i, unique(c(unit, remove_shared)), drop = FALSE], rs$table[, -1])
    rownames(shared) <- NULL
  }

  # (unit, pair) with at least min_obs time points where both are present
  keep <- vapply(seq_len(nrow(pr)), function(j) {
    vapply(tr, function(m) sum(!is.na(m[, pr$y[j]]) & !is.na(m[, pr$x[j]])), integer(1)) >= min_obs
  }, logical(length(tr)))
  keep <- matrix(keep, nrow = length(tr))
  if (!quiet && any(!keep)) {
    warning(sum(!keep), " of ", length(keep), " (unit, pair) combination(s) have fewer than min_obs = ", min_obs,
            " time points with both variables present and were dropped.", call. = FALSE)
  }
  if (!any(keep)) stop("No (unit, pair) has at least min_obs = ", min_obs, " complete time points.", call. = FALSE)

  list(pairs = pr, vars = vars, chk = chk, step = g$step, raw = raw, series = tr, keep = keep,
       series_raw = tr_raw, keep_raw = ok_pairs(tr_raw), shared = shared, start = start,
       remove_shared = remove_shared,
       n_grid = vapply(tr, nrow, integer(1))[rowSums(keep) > 0],
       unit = unit, groups = chk$groups, transform = transform, min_obs = min_obs, time_step = time_step)
}

#' Warn when shared trends are common and transform = "none" (internal)
#' @noRd
lt_trend_warning <- function(series) {
  tr <- unlist(lapply(series, function(m) {
    apply(m, 2, function(v) {
      ok <- !is.na(v)
      if (sum(ok) < 5 || stats::var(v[ok]) == 0) return(NA_real_)
      stats::cor(v[ok], which(ok))
    })
  }), use.names = FALSE)
  tr <- tr[!is.na(tr)]
  if (length(tr) && mean(abs(tr) > 0.5) > 0.25) {
    warning(round(100 * mean(abs(tr) > 0.5)), "% of (unit, variable) series have a strong linear trend ",
            "(|cor with time| > 0.5). Shared trends inflate the CCF at every lag; consider ",
            "transform = \"detrend\".", call. = FALSE)
  }
  invisible(NULL)
}

#' Compute profiles for every kept (unit, pair) (internal)
#' @noRd
lt_profiles_from <- function(prep, L, method, prewhiten = FALSE) {
  pr <- prep$pairs
  lags <- -L:L
  nl <- length(lags)
  parts <- list()
  for (i in seq_along(prep$series)) {
    m <- prep$series[[i]]
    for (j in seq_len(nrow(pr))) {
      if (!prep$keep[i, j]) next
      pw <- lt_prewhiten(m[, pr$y[j]], m[, pr$x[j]], prewhiten)
      cc <- lt_ccf_pair(pw$y, pw$x, L, method, prep$min_obs)
      parts[[length(parts) + 1]] <- list(i = i, j = j, r = cc$r, n = cc$n)
    }
  }
  ui <- vapply(parts, `[[`, integer(1), "i")
  pj <- vapply(parts, `[[`, integer(1), "j")
  out <- prep$chk$units[rep(ui, each = nl), , drop = FALSE]
  out$pair <- pr$pair[rep(pj, each = nl)]
  out$y <- pr$y[rep(pj, each = nl)]
  out$x <- pr$x[rep(pj, each = nl)]
  out$lag <- rep(lags, length(parts))
  out$lag_time <- out$lag * prep$step
  out$r <- unlist(lapply(parts, `[[`, "r"), use.names = FALSE)
  out$n <- unlist(lapply(parts, `[[`, "n"), use.names = FALSE)
  rownames(out) <- NULL
  class(out) <- c("ccf_profiles", "data.frame")
  attr(out, "unit") <- prep$unit
  attr(out, "groups") <- prep$groups
  attr(out, "step") <- prep$step
  attr(out, "lag_max") <- L
  attr(out, "method") <- method
  attr(out, "transform") <- prep$transform
  attr(out, "min_obs") <- prep$min_obs
  attr(out, "time_step") <- prep$time_step
  attr(out, "prewhiten") <- prewhiten
  attr(out, "remove_shared") <- prep$remove_shared
  out
}

#' @export
print.ccf_profiles <- function(x, ...) {
  a <- attributes(x)
  cat("<ccf_profiles> ", length(unique(lt_key(x, a$unit))), " unit(s), ", length(unique(x$pair)),
      " pair(s), lags -", a$lag_max, "..", a$lag_max, " (step ", signif(a$step, 6), "), method = ",
      a$method, ", transform = ", a$transform,
      if (!isFALSE(a$prewhiten) && !is.null(a$prewhiten)) paste0(", prewhiten = ", a$prewhiten),
      if (!is.null(a$remove_shared)) paste0(", remove_shared = ", paste(a$remove_shared, collapse = "+")), "\n", sep = "")
  if (!is.null(a$shared)) {
    med <- tapply(a$shared$shared_r2, a$shared$variable, stats::median, na.rm = TRUE)
    cat("shared component: median R^2 ", paste0(names(med), " ", formatC(med, digits = 2, format = "f"), collapse = ", "),
        "\n", sep = "")
  }
  print(utils::head(as.data.frame(x), 6), ...)
  if (nrow(x) > 6) cat("... ", nrow(x) - 6, " more rows\n", sep = "")
  invisible(x)
}

#' @export
`[.ccf_profiles` <- function(x, ...) {
  keep <- attributes(x)[c("unit", "groups", "step", "lag_max", "method", "transform", "min_obs", "time_step", "prewhiten",
                          "remove_shared", "shared", "shared_coupling")]
  keep <- keep[!vapply(keep, is.null, logical(1))]
  out <- NextMethod()
  core <- c(keep$unit, "pair", "y", "x", "lag", "r", "n")
  if (is.data.frame(out) && all(core %in% names(out))) {
    attributes(out)[names(keep)] <- keep
    class(out) <- c("ccf_profiles", "data.frame")
  } else if (is.data.frame(out)) {
    class(out) <- "data.frame"
  }
  out
}
