# Synthetic data with known structure. Expected values in tests are computed
# here or by hand, never by the package code under test.

# y(t) = x(t - lag) + noise, so y(t + lag) = x(t) + noise: x leads y by `lag`.
sim_pair <- function(n_units = 6, n = 60, lag = 3, noise = 0.3, seed = 1, start = 0) {
  set.seed(seed)
  do.call(rbind, lapply(seq_len(n_units), function(u) {
    x <- as.numeric(stats::filter(rnorm(n + lag), 0.5, method = "recursive"))
    y <- c(rep(NA, lag), x[seq_len(n)])[seq_len(n + lag)] + rnorm(n + lag, sd = noise)
    keep <- (lag + 1):(n + lag)
    data.frame(cell = paste0("c", u), t = start + seq_len(n) - 1, x = x[keep], y = y[keep],
               trt = if (u %% 2) "A" else "B", stringsAsFactors = FALSE)
  }))
}

# r(k) = cor(y(t + k), x(t)) on complete pairs, by brute force
brute_r <- function(y, x, k, min_pairs = 5) {
  n <- length(y)
  t <- seq_len(n)
  t <- t[t + k >= 1 & t + k <= n]
  yy <- y[t + k]
  xx <- x[t]
  ok <- !is.na(yy) & !is.na(xx)
  if (sum(ok) < min_pairs) return(NA_real_)
  cor(yy[ok], xx[ok])
}

quiet <- function(expr) suppressMessages(suppressWarnings(expr))

# keep only warnings matching `pattern` (to test one warning among several)
quiet_but <- function(pattern, expr) {
  withCallingHandlers(suppressMessages(expr), warning = function(w) {
    if (!grepl(pattern, conditionMessage(w))) invokeRestart("muffleWarning")
  })
}
