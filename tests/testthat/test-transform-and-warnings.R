test_that("detrend removes a least-squares line per unit and variable", {
  d <- sim_pair(n_units = 2, lag = 1)
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 3, transform = "detrend"))
  u <- d[d$cell == "c2", ]
  ry <- resid(lm(u$y ~ seq_along(u$y)))
  rx <- resid(lm(u$x ~ seq_along(u$x)))
  want <- vapply(-3:3, function(k) brute_r(ry, rx, k), numeric(1))
  expect_equal(p$r[p$cell == "c2"], unname(want), tolerance = 1e-10)
})

test_that("diff uses first differences on the grid", {
  d <- sim_pair(n_units = 2, lag = 1)
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 3, transform = "diff"))
  u <- d[d$cell == "c1", ]
  want <- vapply(-3:3, function(k) brute_r(diff(u$y), diff(u$x), k), numeric(1))
  expect_equal(p$r[p$cell == "c1"], want, tolerance = 1e-12)
})

test_that("shared trends warn with transform = 'none'", {
  d <- sim_pair(n_units = 4, lag = 1)
  d$x <- d$x + d$t / 5
  d$y <- d$y + d$t / 5
  expect_warning(suppressMessages(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 3)), "trend")
  expect_no_warning(suppressMessages(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 3,
                                                  transform = "detrend")))
})

test_that("short (unit, pair) are dropped with a warning (min_obs)", {
  d <- sim_pair(n_units = 3, n = 40, lag = 1)
  d$y[d$cell == "c1"][-(1:8)] <- NA
  expect_warning(p <- suppressMessages(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 3)),
                 "1 of 3 .* fewer than min_obs")
  expect_false("c1" %in% p$cell)
  expect_error(ccf_profiles(d, y ~ x, unit = "cell", time = "t", min_obs = 2), "at least 5")
})

test_that("lag_max default and warnings", {
  d <- sim_pair(n_units = 3, n = 60, lag = 1)
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t"))
  expect_equal(attr(p, "lag_max"), floor(10 * log10(60 / 2)))
  long <- rbind(d, transform(sim_pair(n_units = 1, n = 400, seed = 5), cell = "long"))
  expect_warning(suppressMessages(ccf_profiles(long, y ~ x, unit = "cell", time = "t")), "more than 4x")
  expect_warning(suppressMessages(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 57)), "too short")
  expect_error(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 2.5), "whole number")
})
