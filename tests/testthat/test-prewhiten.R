test_that("prewhiten = FALSE is the default and changes nothing", {
  d <- sim_pair()
  a <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5))
  b <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5, prewhiten = FALSE))
  expect_identical(a$r, b$r)
})

test_that("prewhiten = 1 equals a hand-built AR(1) Yule-Walker filter", {
  d <- sim_pair(n_units = 3, n = 80)
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 4, prewhiten = 1))
  for (u in unique(d$cell)) {
    x <- d$x[d$cell == u]; y <- d$y[d$cell == u]
    xc <- x - mean(x); yc <- y - mean(y)
    phi <- sum(xc[-1] * xc[-length(xc)]) / sum(xc^2) # lag-1 autocorrelation
    ex <- c(NA, xc[-1] - phi * xc[-length(xc)])
    ey <- c(NA, yc[-1] - phi * yc[-length(yc)])
    want <- vapply(-4:4, function(k) brute_r(ey, ex, k), numeric(1))
    expect_equal(p$r[p$cell == u], want, tolerance = 1e-10)
  }
})

test_that("prewhitening removes the echo of a persistent x at negative and neighbouring lags", {
  set.seed(3)
  d <- do.call(rbind, lapply(1:20, function(u) {
    x <- as.numeric(stats::filter(rnorm(203), 0.8, method = "recursive"))
    y <- c(rep(NA, 3), x[1:200]) + rnorm(203, sd = 0.5) # x leads y by 3
    data.frame(cell = u, t = 1:200, x = x[4:203], y = y[4:203])
  }))
  raw <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 6))
  pw <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 6, prewhiten = TRUE))
  m <- function(p, k) mean(p$r[p$lag == k])
  expect_gt(m(raw, 1), 0.5)            # AR(0.8) spreads the peak widely
  expect_lt(abs(m(pw, 1)), 0.1)        # and prewhitening removes the spread
  expect_lt(abs(m(pw, -2)), 0.1)
  expect_gt(m(pw, 3), 0.7)             # the true lag survives
  expect_true(all(ccf_features(pw)$peak_lag == 3))
})

test_that("bad prewhiten values are errors; settings are carried and checked", {
  d <- sim_pair()
  for (bad in list(NA, -1, 1.5, "yes", c(TRUE, FALSE))) {
    expect_error(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", prewhiten = bad)), "prewhiten")
  }
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 4, prewhiten = TRUE))
  f <- ccf_features(p)
  expect_identical(attr(f, "prewhiten"), TRUE)
  expect_identical(attr(f[1:2, ], "prewhiten"), TRUE)
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 4, n_rep = 2, seed = 1))
  expect_error(ccf_compare(f, nul), "prewhiten")
  nul2 <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 4, n_rep = 2, seed = 1, prewhiten = TRUE))
  expect_silent(ccf_compare(f, nul2))
  # with the identity permutation the null equals the observed features
  me <- nul2[nul2$self, ]
  ob <- f[match(me$cell, f$cell), ]
  expect_equal(me$peak_r, ob$peak_r)
})
