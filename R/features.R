# Features (SPEC section 6)

#' Relationship features from cross-correlation profiles
#'
#' Reduces each (unit, pair) profile to features with fixed definitions
#' (`docs/SPEC.md`, section 6). L is `lag_max`.
#'
#' \describe{
#'   \item{r0}{r at lag 0}
#'   \item{peak_lag, peak_r, peak_time, peak_n}{the lag of the largest |r|
#'     among lags with at least `min_obs` complete pairs (ties: the smaller
#'     |k|, then the more negative k), r there with its sign, the lag in time
#'     units, and the number of pairs there}
#'   \item{pos_mean, neg_mean, asym}{mean r over lags 1..L and -L..-1, and
#'     their difference (> 0: x leads y)}
#'   \item{central_mean}{mean r over |k| <= max(1, floor(L / 4 + 0.5))}
#'   \item{n0}{complete pairs at lag 0}
#'   \item{at_boundary}{the peak is at the outermost lag that could be the
#'     peak (L, or less where outer lags have too few pairs): the true peak
#'     may lie beyond it}
#' }
#'
#' @param profiles output of [ccf_profiles()] (rows may be filtered, but each
#'   kept profile must have all its lags)
#' @return a data frame with one row per (unit, pair): the unit and group
#'   columns, `pair`, `y`, `x` and the features above. When the profiles were
#'   computed with `remove_shared`, also `raw_r0` and `raw_peak_r` (without
#'   removal), `shared_r0` = `raw_r0` - `r0` (the part of the lag-0 coupling
#'   that is shared), and `shared_r2_x`, `shared_r2_y`, `shared_beta_x`,
#'   `shared_beta_y` (see [ccf_profiles()]).
#' @examples
#' p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
#'                   groups = c("catchment", "season"), lag_max = 10)
#' f <- ccf_features(p)
#' aggregate(peak_lag ~ catchment, f, median)
#' @export
ccf_features <- function(profiles) {
  a <- attributes(profiles)
  if (!inherits(profiles, "ccf_profiles") || is.null(a$lag_max)) {
    stop("`profiles` must be the output of ccf_profiles().", call. = FALSE)
  }
  L <- a$lag_max
  nl <- 2L * L + 1L
  lags <- -L:L
  ok_shape <- nrow(profiles) %% nl == 0 && identical(as.integer(profiles$lag), rep(lags, nrow(profiles) %/% nl))
  key <- paste(lt_key(profiles, a$unit), profiles$pair, sep = "\t")
  if (ok_shape) ok_shape <- all(key[seq(1, nrow(profiles), by = nl)] == key[seq(nl, nrow(profiles), by = nl)])
  if (!ok_shape) {
    o <- order(match(key, unique(key)), profiles$lag)
    profiles <- profiles[o, ]
    key <- key[o]
    tab <- table(factor(key, levels = unique(key)))
    if (any(tab != nl) || !identical(as.integer(profiles$lag), rep(lags, length(tab)))) {
      stop("Each (unit, pair) profile must contain every lag from -", L, " to ", L,
           " exactly once; filter by unit or pair, not by lag.", call. = FALSE)
    }
  }
  R <- matrix(profiles$r, ncol = nl, byrow = TRUE)
  N <- matrix(profiles$n, ncol = nl, byrow = TRUE)
  first <- seq(1, nrow(profiles), by = nl)
  meta <- as.data.frame(profiles)[first, c(a$unit, setdiff(a$groups, a$unit), "pair", "y", "x"), drop = FALSE]
  min_obs <- if (is.null(a$min_obs)) 5 else a$min_obs
  out <- cbind(meta, lt_features_matrix(R, N, L, a$step, min_obs))
  rownames(out) <- NULL
  out <- lt_shared_columns(out, a)
  lt_set_settings(out, a)
}

#' Features from a matrix of profiles, one row per profile (internal)
#' @noRd
lt_features_matrix <- function(R, N, L, step, min_obs) {
  lags <- -L:L
  rmean <- function(cols) {
    v <- rowMeans(R[, cols, drop = FALSE], na.rm = TRUE)
    v[is.nan(v)] <- NA_real_
    v
  }
  ord <- order(abs(lags), lags) # tie order: smaller |k|, then more negative k
  A <- abs(R[, ord, drop = FALSE])
  A[N[, ord, drop = FALSE] < min_obs] <- NA # too few pairs to be the peak
  none <- rowSums(!is.na(A)) == 0
  A[is.na(A)] <- -1
  best <- ord[max.col(A, ties.method = "first")]
  best[none] <- NA_integer_
  elig <- !is.na(R) & N >= min_obs
  lmax_ok <- apply(elig, 1, function(e) if (any(e)) max(abs(lags[e])) else NA_integer_)
  peak_lag <- lags[best]
  peak_r <- R[cbind(seq_len(nrow(R)), best)]
  central <- abs(lags) <= max(1, floor(L / 4 + 0.5))
  pos <- rmean(lags > 0)
  neg <- rmean(lags < 0)
  data.frame(
    r0 = R[, L + 1],
    peak_lag = as.integer(peak_lag),
    peak_r = peak_r,
    peak_time = peak_lag * step,
    peak_n = as.integer(N[cbind(seq_len(nrow(N)), best)]),
    pos_mean = pos,
    neg_mean = neg,
    asym = pos - neg,
    central_mean = rmean(central),
    n0 = as.integer(N[, L + 1]),
    at_boundary = abs(peak_lag) == lmax_ok
  )
}

#' Copy analysis settings onto a features or null table (internal)
#' @noRd
lt_set_settings <- function(out, a) {
  for (nm in c("unit", "groups", "step", "lag_max", "method", "transform", "min_obs", "time_step", "prewhiten",
              "remove_shared")) {
    attr(out, nm) <- a[[nm]]
  }
  out
}
