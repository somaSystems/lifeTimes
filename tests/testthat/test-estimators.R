# Invariant 7

test_that("method = 'ccf' equals stats::ccf(y, x, na.action = na.pass)", {
  d <- sim_pair(n_units = 3, lag = 2)
  d$x[c(3, 30)] <- NA
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 7, method = "ccf"))
  for (u in unique(d$cell)) {
    s <- d[d$cell == u, ]
    want <- as.numeric(stats::ccf(s$y, s$x, lag.max = 7, na.action = na.pass, plot = FALSE)$acf)
    expect_equal(p$r[p$cell == u], want, tolerance = 0)
  }
})

test_that("method = 'ccf' reproduces lifeTimes 0.1.1 on the river data", {
  fx <- readRDS(test_path("fixtures", "rivers_ccf_v011.rds"))
  sub <- rivers[rivers$key %in% fx$key, ]
  p <- quiet(ccf_profiles(sub, flow ~ rainfall, unit = "key", time = "day", lag_max = 16, method = "ccf"))
  m <- merge(as.data.frame(p)[c("key", "lag", "r")], fx, by = c("key", "lag"))
  expect_equal(nrow(m), nrow(fx))
  expect_equal(m$r, m$r_011, tolerance = 1e-12)
})

test_that("pearson uses complete pairs, counts them, and needs at least 5", {
  y <- c(1, 3, 2, 5, 4, NA, 6, 8, 7, 9, 10, 12)
  x <- c(2, 1, 4, 3, NA, 5, 7, 6, 9, 8, 11, 10)
  d <- data.frame(u = "a", t = 1:12, y = y, x = x)
  p <- quiet(ccf_profiles(d, y ~ x, unit = "u", time = "t", lag_max = 8, min_obs = 5))
  for (k in -8:8) {
    tt <- (1:12)[(1:12) + k >= 1 & (1:12) + k <= 12]
    nk <- sum(!is.na(y[tt + k]) & !is.na(x[tt]))
    expect_equal(p$n[p$lag == k], nk, info = k)
    expect_equal(p$r[p$lag == k], brute_r(y, x, k), tolerance = 1e-12, info = k)
  }
  expect_true(is.na(p$r[p$lag == 8]))
})

test_that("zero variance at a lag gives NA, not an error", {
  d <- data.frame(u = "a", t = 1:20, y = c(rep(1, 10), 1:10), x = rnorm(20))
  p <- quiet(ccf_profiles(d, y ~ x, unit = "u", time = "t", lag_max = 10))
  expect_true(is.na(p$r[p$lag == -10])) # y[1..10] constant
})

test_that("ccf shrinks towards 0 at large lags; pearson does not", {
  set.seed(3)
  z <- rnorm(80)
  d <- data.frame(u = "a", t = 1:60, x = z[21:80], y = z[1:60]) # y(t + 20) = x(t)
  pp <- quiet(ccf_profiles(d, y ~ x, unit = "u", time = "t", lag_max = 20))
  pc <- quiet(ccf_profiles(d, y ~ x, unit = "u", time = "t", lag_max = 20, method = "ccf"))
  expect_equal(pp$r[pp$lag == 20], 1)
  expect_lt(pc$r[pc$lag == 20], 0.8)
})
