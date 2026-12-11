# Invariant 8 and the feature definitions (SPEC section 6)

# A profiles object built by hand, so the expected features are known.
fake_profiles <- function(r, L) {
  stopifnot(length(r) == 2 * L + 1)
  p <- data.frame(u = "a", pair = "y ~ x", y = "y", x = "x", lag = -L:L, lag_time = (-L:L) * 2,
                  r = r, n = 50L, stringsAsFactors = FALSE)
  class(p) <- c("ccf_profiles", "data.frame")
  attr(p, "unit") <- "u"
  attr(p, "groups") <- character(0)
  attr(p, "step") <- 2
  attr(p, "lag_max") <- L
  p
}

test_that("features follow their definitions", {
  r <- c(-0.1, 0.2, 0.3, 0.5, -0.7, 0.1, 0.0, 0.4, 0.2) # lags -4..4
  f <- ccf_features(fake_profiles(r, 4))
  expect_equal(f$r0, -0.7)
  expect_equal(f$peak_lag, 0L) # largest |r| is -0.7, at lag 0
  expect_equal(f$peak_r, -0.7)
  expect_equal(f$peak_time, 0)
  expect_equal(f$pos_mean, mean(c(0.1, 0.0, 0.4, 0.2)))
  expect_equal(f$neg_mean, mean(c(-0.1, 0.2, 0.3, 0.5)))
  expect_equal(f$asym, f$pos_mean - f$neg_mean)
  expect_equal(f$central_mean, mean(c(0.5, -0.7, 0.1))) # |k| <= round(4 / 4) = 1
  expect_false(f$at_boundary)
})

test_that("the peak keeps its sign and is the largest |r|", {
  r <- c(0.1, 0.2, -0.9, 0.3, 0.8) # lags -2..2
  f <- ccf_features(fake_profiles(r, 2))
  expect_equal(f$peak_lag, 0L)
  expect_equal(f$peak_r, -0.9)
})

test_that("peak ties go to the smaller |k|, then the more negative k", {
  f1 <- ccf_features(fake_profiles(c(0.5, 0.1, 0.2, 0.5, 0.1), 2)) # |r| 0.5 at -2 and +1
  expect_equal(f1$peak_lag, 1L)
  f2 <- ccf_features(fake_profiles(c(0.1, -0.5, 0.2, 0.5, 0.1), 2)) # 0.5 at -1 and +1
  expect_equal(f2$peak_lag, -1L)
  expect_equal(f2$peak_r, -0.5)
})

test_that("at_boundary flags a peak at either end", {
  expect_true(ccf_features(fake_profiles(c(0.9, 0.1, 0.2, 0.1, 0.1), 2))$at_boundary)
  expect_true(ccf_features(fake_profiles(c(0.1, 0.1, 0.2, 0.1, -0.9), 2))$at_boundary)
})

test_that("missing r is ignored; an all-NA profile gives NA features", {
  f <- ccf_features(fake_profiles(c(NA, 0.2, 0.3, NA, 0.1), 2))
  expect_equal(f$pos_mean, 0.1)
  expect_equal(f$neg_mean, 0.2)
  expect_equal(f$peak_lag, 0L)
  g <- ccf_features(fake_profiles(rep(NA_real_, 5), 2))
  expect_true(is.na(g$peak_lag) && is.na(g$peak_r) && is.na(g$asym) && is.na(g$at_boundary))
})

test_that("central_mean uses at least lags -1..1", {
  f <- ccf_features(fake_profiles(c(0.9, 0.1, 0.5, 0.3, 0.9), 2)) # round(2 / 4) = 0 -> 1
  expect_equal(f$central_mean, mean(c(0.1, 0.5, 0.3)))
})

test_that("features work on profiles filtered by pair, not by lag", {
  d <- sim_pair(n_units = 3, lag = 2)
  d$z <- d$x + rnorm(nrow(d))
  p <- quiet(ccf_profiles(d, list(y ~ x, y ~ z), unit = "cell", time = "t", lag_max = 5))
  f <- ccf_features(p[p$pair == "y ~ z", ])
  expect_equal(nrow(f), 3)
  expect_error(ccf_features(p[p$lag != 0, ]), "every lag")
  expect_error(ccf_features(as.data.frame(p)), "output of ccf_profiles")
})

test_that("features are per (unit, pair), never pooled across pairs (invariant 6)", {
  d <- sim_pair(n_units = 3, lag = 2)
  d$z <- -d$x
  p <- quiet(ccf_profiles(d, list(y ~ x, y ~ z), unit = "cell", time = "t", lag_max = 5))
  f <- ccf_features(p)
  expect_equal(nrow(f), 6)
  expect_equal(f$peak_r[f$pair == "y ~ z"], -f$peak_r[f$pair == "y ~ x"], tolerance = 1e-12)
})

test_that("only lags with at least min_obs pairs can be the peak; peak_n reports pairs", {
  p <- fake_profiles(c(0.95, 0.1, 0.4, 0.2, 0.1), 2)
  p$n <- c(6L, 30L, 30L, 30L, 6L)
  attr(p, "min_obs") <- 10
  f <- ccf_features(p)
  expect_equal(f$peak_lag, 0L)
  expect_equal(f$peak_n, 30L)
  attr(p, "min_obs") <- 5
  expect_equal(ccf_features(p)$peak_lag, -2L)
  expect_equal(ccf_features(p)$peak_n, 6L)
})

test_that("short white-noise tracks do not pile peaks at the boundary", {
  set.seed(8)
  d <- data.frame(cell = rep(1:400, each = 20), t = rep(1:20, 400), x = rnorm(8000), y = rnorm(8000))
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t"))
  expect_equal(attr(p, "lag_max"), 5L) # capped at n / 4
  f <- ccf_features(p)
  expect_lt(mean(f$at_boundary), 2 * 2 / 11) # 2 of 11 lags; was ~2x that before
  expect_true(all(f$peak_n >= 10))
})

test_that("at_boundary is relative to the outermost lag that could be the peak", {
  p <- fake_profiles(c(0.1, 0.9, 0.2, 0.1, 0.1), 2)
  p$n <- c(4L, 30L, 30L, 30L, 4L) # lags -2 and 2 have too few pairs
  attr(p, "min_obs") <- 10
  f <- ccf_features(p)
  expect_equal(f$peak_lag, -1L)
  expect_true(f$at_boundary)
})
