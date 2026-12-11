# Transforms and estimators (SPEC sections 3 and 4)

#' Transform one series on its grid (internal)
#' @noRd
lt_transform <- function(v, transform) {
  switch(transform,
    none = v,
    detrend = {
      pos <- seq_along(v)
      ok <- !is.na(v)
      out <- rep(NA_real_, length(v))
      if (sum(ok) >= 3) {
        b <- stats::cov(pos[ok], v[ok]) / stats::var(pos[ok])
        a <- mean(v[ok]) - b * mean(pos[ok])
        out[ok] <- v[ok] - (a + b * pos[ok])
      }
      out
    },
    diff = if (length(v) < 2) numeric(0) else v[-1] - v[-length(v)]
  )
}

#' Pairs (y[t + k], x[t]) as index vectors into y and x (internal)
#' @noRd
lt_lag_index <- function(n, k) {
  if (k >= 0) {
    if (k >= n) return(list(y = integer(0), x = integer(0)))
    list(y = (1 + k):n, x = 1:(n - k))
  } else {
    if (-k >= n) return(list(y = integer(0), x = integer(0)))
    list(y = 1:(n + k), x = (1 - k):n)
  }
}

#' CCF of one (y, x) pair: r(k) = cor(y(t + k), x(t)), k = -L..L (internal)
#'
#' y and x are on the same grid (same length). Returns list(r, n).
#' @noRd
lt_ccf_pair <- function(y, x, L, method, min_pairs = 5) {
  n_t <- length(y)
  lags <- -L:L
  r <- rep(NA_real_, length(lags))
  n <- integer(length(lags))
  ny <- !is.na(y)
  nx <- !is.na(x)
  for (i in seq_along(lags)) {
    ix <- lt_lag_index(n_t, lags[i])
    ok <- ny[ix$y] & nx[ix$x]
    n[i] <- sum(ok)
    if (method == "pearson" && n[i] >= min_pairs) {
      yy <- y[ix$y][ok]
      xx <- x[ix$x][ok]
      if (max(yy) == min(yy) || max(xx) == min(xx)) next # zero variance
      yy <- yy - sum(yy) / n[i]
      xx <- xx - sum(xx) / n[i]
      syy <- sum(yy * yy)
      sxx <- sum(xx * xx)
      r[i] <- sum(yy * xx) / sqrt(syy * sxx)
    }
  }
  if (method == "ccf") r <- lt_stats_ccf(y, x, L)
  list(r = r, n = n)
}

#' Exactly stats::ccf(y, x, na.action = na.pass), padded to -L..L (internal)
#' @noRd
lt_stats_ccf <- function(y, x, L) {
  out <- rep(NA_real_, 2 * L + 1)
  if (length(y) < 2 || all(is.na(y)) || all(is.na(x))) return(out)
  Lu <- min(L, length(y) - 1)
  cc <- tryCatch(
    stats::ccf(y, x, lag.max = Lu, na.action = stats::na.pass, plot = FALSE),
    error = function(e) NULL
  )
  if (is.null(cc)) return(out)
  v <- as.numeric(cc$acf)
  v[!is.finite(v)] <- NA_real_
  out[(L + 1 - Lu):(L + 1 + Lu)] <- v
  out
}

#' Default and checked lag_max (internal)
#' @noRd
lt_lag_max <- function(lag_max, n_grid, min_obs = 5) {
  n_grid <- n_grid[n_grid > 0]
  if (is.null(lag_max)) {
    n_med <- stats::median(n_grid)
    # stats::ccf default for the median unit, capped at a quarter of its length
    lag_max <- max(1L, as.integer(min(floor(10 * log10(n_med / 2)), floor(n_med / 4))))
    if (max(n_grid) > 4 * min(n_grid)) {
      warning("Unit grid lengths differ by more than 4x (", min(n_grid), " to ", max(n_grid),
              " time points); the default lag_max (", lag_max, ", from the median unit) may be shorter ",
              "than the true peak lag in long units. Set `lag_max` deliberately.", call. = FALSE)
    }
  } else {
    if (!is.numeric(lag_max) || length(lag_max) != 1 || !is.finite(lag_max) || lag_max < 1 ||
        lag_max != round(lag_max)) {
      stop("`lag_max` must be one positive whole number (in time steps).", call. = FALSE)
    }
    lag_max <- as.integer(lag_max)
  }
  short <- sum(lag_max > n_grid - min_obs)
  if (short > 0) {
    warning(short, " unit(s) have grids too short for lag_max = ", lag_max, " (fewer than min_obs = ", min_obs,
            " pairs at the outer lags): r is NA there. Consider a smaller `lag_max`.", call. = FALSE)
  }
  lag_max
}

#' Check the prewhiten argument (internal)
#' @noRd
lt_check_prewhiten <- function(prewhiten) {
  ok <- (is.logical(prewhiten) && length(prewhiten) == 1 && !is.na(prewhiten)) ||
    (is.numeric(prewhiten) && length(prewhiten) == 1 && is.finite(prewhiten) && prewhiten >= 1 &&
       prewhiten == round(prewhiten))
  if (!ok) stop("`prewhiten` must be FALSE, TRUE (order chosen by AIC) or one positive whole number (a fixed AR order).",
                call. = FALSE)
  if (is.numeric(prewhiten)) as.integer(prewhiten) else prewhiten
}

#' Pre-whiten one (y, x) pair with an AR filter fitted to x (internal)
#'
#' Fits x(t) - mu = sum_i phi_i (x(t - i) - mu) + e(t) by Yule-Walker
#' (order by AIC up to min(10, n %/% 10), or fixed), then applies the same
#' filter z(t) - sum_i phi_i z(t - i) to the centred x and the centred y.
#' The first p points become NA, and NA propagates p steps forward.
#' Returns list(y, x, order).
#' @noRd
lt_prewhiten <- function(y, x, prewhiten) {
  if (isFALSE(prewhiten)) return(list(y = y, x = x, order = NA_integer_))
  ok <- !is.na(x)
  if (sum(ok) < 10 || stats::var(x[ok]) == 0) return(list(y = y, x = x, order = 0L))
  fixed <- is.numeric(prewhiten)
  omax <- if (fixed) prewhiten else max(1L, min(10L, sum(ok) %/% 10L))
  fit <- tryCatch(stats::ar.yw(x, aic = !fixed, order.max = omax, na.action = stats::na.pass, demean = TRUE),
                  error = function(e) NULL)
  phi <- if (is.null(fit)) numeric(0) else as.numeric(fit$ar)
  centre <- function(z) z - mean(z, na.rm = TRUE)
  if (!length(phi)) return(list(y = centre(y), x = centre(x), order = 0L))
  flt <- function(z) as.numeric(stats::filter(centre(z), c(1, -phi), method = "convolution", sides = 1))
  list(y = flt(y), x = flt(x), order = length(phi))
}
