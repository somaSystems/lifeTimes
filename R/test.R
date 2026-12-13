# Testing a difference in a feature between two groups (SPEC section 7a)

#' Test a difference in a feature between two groups
#'
#' Compares a feature (e.g. `peak_r`) between the two levels of `contrast`,
#' counting independent units correctly.
#'
#' \itemize{
#'   \item Rows are first averaged within each independent unit and group
#'     (`unit`), so repeated measurements of one unit count once.
#'   \item With `pair_by`, the two groups are paired (e.g. winter and summer
#'     of the same year): the test is on the within-pair differences, by a
#'     paired t-test and by random sign flips.
#'   \item Without `pair_by`, the groups are independent: Welch's t-test, and a
#'     permutation test that shuffles the group labels among units, only
#'     within `block` if given (e.g. hydrometric area), so that units are
#'     compared with their neighbours.
#' }
#'
#' When `feature` is `"peak_r"` and the peaks of a group are scattered
#' across lags (interquartile range of `peak_lag` above half of `lag_max`),
#' there is probably no real peak, and `peak_r` is the largest wiggle of
#' noise, positive or negative. A warning then suggests `r0` or another
#' fixed lag.
#'
#' Correlations are bounded, so by default they are analysed on Fisher's z
#' scale (`atanh`); group means are reported back on the r scale.
#'
#' @param features output of [ccf_features()] or any data frame with the
#'   columns named below
#' @param feature the numeric column to compare
#' @param contrast the column whose two levels are compared
#' @param levels the two levels, in order (difference = first - second);
#'   default: the two levels present
#' @param unit column(s) identifying independent units; rows are averaged
#'   within (unit, level). Default: each row is a unit. Ignored with `pair_by`.
#' @param pair_by column(s) that pair an observation of the first level with
#'   one of the second (e.g. `"syear"`); rows are averaged within (pair,
#'   level) and incomplete pairs are dropped
#' @param block column(s) within which labels are shuffled (between-group
#'   test only); must be constant within units
#' @param transform `"fisher"` (default: `atanh`, values clamped to
#'   |r| < 1) or `"none"`
#' @param n_perm number of permutations
#' @param seed an integer for reproducibility; the caller's random number
#'   state is restored afterwards
#' @return a one-row data frame of class `ccf_test`: `feature`, `level1`,
#'   `level2`, `mean1`, `mean2` (group means, back-transformed), `estimate`
#'   (difference in means on the analysis scale), `conf_low`, `conf_high`
#'   (95% t interval), `n1`, `n2` (independent units, or pairs), `p_t`,
#'   `p_perm`, `method`.
#' @examples
#' p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
#'                   groups = c("catchment", "season", "year"), lag_max = 10)
#' f <- ccf_features(p)
#' ash <- f[f$catchment == "Ash at Mardock", ]
#' ccf_test(ash, "peak_r", contrast = "season", levels = c("winter", "summer"),
#'          pair_by = "year", seed = 1)
#' @export
ccf_test <- function(features, feature = "peak_r", contrast, levels = NULL, unit = NULL, pair_by = NULL, block = NULL,
                     transform = c("fisher", "none"), n_perm = 9999, seed = NULL) {
  transform <- match.arg(transform)
  if (!is.data.frame(features)) stop("`features` must be a data frame.", call. = FALSE)
  need <- c(feature, contrast, unit, pair_by, block)
  absent <- setdiff(need, names(features))
  if (length(absent)) stop("Column(s) not found: ", paste(absent, collapse = ", "), call. = FALSE)
  if (length(feature) != 1 || !is.numeric(features[[feature]])) stop("`feature` must name one numeric column.", call. = FALSE)
  if (length(contrast) != 1) stop("`contrast` must name one column.", call. = FALSE)
  if (!is.numeric(n_perm) || length(n_perm) != 1 || n_perm < 1) stop("`n_perm` must be a positive number.", call. = FALSE)
  if (!is.null(pair_by) && !is.null(block)) stop("`block` is for the between-group test; it is not used with `pair_by`.", call. = FALSE)
  g <- as.character(features[[contrast]])
  if (is.null(levels)) levels <- sort(unique(g[!is.na(g)]))
  if (length(levels) != 2) stop("`contrast` must have exactly two levels (or give `levels`).", call. = FALSE)
  d <- features[!is.na(g) & g %in% levels & !is.na(features[[feature]]), , drop = FALSE]
  g <- as.character(d[[contrast]])
  lt_warn_scattered_peaks(d, feature, g, levels, attr(features, "lag_max"))
  v <- d[[feature]]
  if (transform == "fisher") {
    if (any(abs(v) > 1)) stop("`transform = \"fisher\"` needs values in [-1, 1]; use transform = \"none\".", call. = FALSE)
    v <- atanh(pmax(pmin(v, 1 - 1e-6), -1 + 1e-6))
  }
  back <- if (transform == "fisher") tanh else identity

  if (!is.null(seed)) {
    had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had) old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else
      rm(".Random.seed", envir = globalenv()), add = TRUE)
    set.seed(seed)
  }

  if (!is.null(pair_by)) {
    pk <- lt_key(d, pair_by)
    m1 <- tapply(v[g == levels[1]], pk[g == levels[1]], mean)
    m2 <- tapply(v[g == levels[2]], pk[g == levels[2]], mean)
    both <- intersect(names(m1), names(m2))
    if (length(both) < 2) stop("Fewer than 2 complete pairs.", call. = FALSE)
    a <- m1[both]
    b <- m2[both]
    dd <- a - b
    tt <- lt_safe_t(dd)
    obs <- mean(dd)
    flips <- replicate(n_perm, mean(dd * sample(c(-1, 1), length(dd), replace = TRUE)))
    p_perm <- (1 + sum(abs(flips) >= abs(obs) - 1e-12)) / (1 + n_perm)
    out <- data.frame(n1 = length(both), n2 = length(both), mean1 = back(mean(a)), mean2 = back(mean(b)),
                      estimate = obs, conf_low = tt$conf.int[1], conf_high = tt$conf.int[2], p_t = tt$p.value,
                      p_perm = p_perm,
                      method = paste0("paired by ", paste(pair_by, collapse = " + "), ": t-test and ", n_perm,
                                      " sign flips", if (transform == "fisher") ", on Fisher z" else ""))
  } else {
    uk <- if (is.null(unit)) as.character(seq_len(nrow(d))) else lt_key(d, unit)
    key <- paste(uk, g, sep = "\t")
    first <- !duplicated(key)
    z <- tapply(v, factor(key, levels = unique(key)), mean)
    gg <- g[first]
    if (any(duplicated(uk[first]))) {
      stop("Some units appear in both levels of `contrast`; use `pair_by` for a paired design.", call. = FALSE)
    }
    if (sum(gg == levels[1]) < 2 || sum(gg == levels[2]) < 2) stop("Each level needs at least 2 units.", call. = FALSE)
    bk <- if (is.null(block)) rep("all", length(gg)) else lt_key(d[first, , drop = FALSE], block)
    if (!is.null(block)) {
      mixed <- tapply(gg, bk, function(x) length(unique(x)) > 1)
      if (!any(mixed)) stop("No block contains both levels, so labels cannot be shuffled within blocks.", call. = FALSE)
      if (!all(mixed)) {
        warning(sum(!mixed), " block(s) contain only one level and add nothing to the permutation test.", call. = FALSE)
      }
    }
    is1 <- gg == levels[1]
    diffm <- function(lab) mean(z[lab]) - mean(z[!lab])
    obs <- diffm(is1)
    idx <- split(seq_along(is1), bk)
    perm <- replicate(n_perm, {
      lab <- is1
      for (ix in idx) lab[ix] <- lab[ix][sample.int(length(ix))]
      diffm(lab)
    })
    p_perm <- (1 + sum(abs(perm) >= abs(obs) - 1e-12)) / (1 + n_perm)
    tt <- lt_safe_t(z[is1], z[!is1])
    out <- data.frame(n1 = sum(is1), n2 = sum(!is1), mean1 = back(mean(z[is1])), mean2 = back(mean(z[!is1])),
                      estimate = obs, conf_low = tt$conf.int[1], conf_high = tt$conf.int[2], p_t = tt$p.value,
                      p_perm = p_perm,
                      method = paste0("independent units", if (!is.null(unit)) paste0(" (", paste(unit, collapse = " + "), ")"),
                                      ": Welch t-test and ", n_perm, " label shuffles",
                                      if (!is.null(block)) paste0(" within ", paste(block, collapse = " + ")),
                                      if (transform == "fisher") ", on Fisher z" else ""))
  }
  out <- cbind(data.frame(feature = feature, level1 = levels[1], level2 = levels[2]), out)
  class(out) <- c("ccf_test", "data.frame")
  out
}

#' @export
print.ccf_test <- function(x, ...) {
  cat(x$method, "\n", sep = "")
  y <- x
  class(y) <- "data.frame"
  print(y[, setdiff(names(y), "method")], row.names = FALSE, digits = 3)
  invisible(x)
}

#' t-test that gives NA instead of an error for constant data (internal)
#' @noRd
lt_safe_t <- function(x, y = NULL) {
  tryCatch(if (is.null(y)) stats::t.test(x) else stats::t.test(x, y),
           error = function(e) list(p.value = NA_real_, conf.int = c(NA_real_, NA_real_)))
}

#' Warn when peak_r is probably noise: peaks scattered across lags (internal)
#' @noRd
lt_warn_scattered_peaks <- function(d, feature, g, levels, lag_max) {
  if (feature != "peak_r" || !"peak_lag" %in% names(d)) return(invisible())
  if (is.null(lag_max)) lag_max <- max(abs(d$peak_lag), na.rm = TRUE)
  for (lv in levels) {
    lg <- d$peak_lag[g == lv]
    lg <- lg[!is.na(lg)]
    if (length(lg) < 4) next
    q <- stats::quantile(lg, c(0.25, 0.75), names = FALSE)
    if (q[2] - q[1] > lag_max / 2) {
      warning("peak_r in '", lv, "' looks like noise: half its peaks lie between lag ", q[1], " and ", q[2],
              ", spread across the window. Consider r0 (same-day) or another fixed lag.", call. = FALSE)
    }
  }
  invisible()
}
