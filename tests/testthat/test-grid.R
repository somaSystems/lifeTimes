# Invariant 5

test_that("missing frames are inserted as NA so one lag is one step", {
  d <- sim_pair(n_units = 3, n = 60, lag = 3)
  full <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 6))
  gap <- d[!(d$cell == "c1" & d$t %in% c(10, 11, 30)), ]
  expect_message(p <- suppressWarnings(ccf_profiles(gap, y ~ x, unit = "cell", time = "t", lag_max = 6)),
                 "Inserted 3 missing time point")
  # expected: brute force on the series with NA in place of the dropped frames
  u <- d[d$cell == "c1", ]
  u$x[u$t %in% c(10, 11, 30)] <- NA
  u$y[u$t %in% c(10, 11, 30)] <- NA
  want <- vapply(-6:6, function(k) brute_r(u$y, u$x, k), numeric(1))
  expect_equal(p$r[p$cell == "c1"], want, tolerance = 1e-12)
  expect_equal(ccf_features(p)$peak_lag, c(3L, 3L, 3L))
  g <- quiet(ccf_grid(gap, unit = "cell", time = "t"))
  expect_equal(g$inserted, c(3L, 0L, 0L))
  expect_equal(g$n_grid, c(60L, 60L, 60L))
})

test_that("each unit keeps its own start time (offset acquisitions)", {
  d <- sim_pair(n_units = 4, lag = 2)
  off <- d
  off$t <- off$t * 300 + c(c1 = 0, c2 = 7, c3 = 13, c4 = 21)[off$cell] # stage positions seconds apart
  a <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5))
  b <- quiet(ccf_profiles(off, y ~ x, unit = "cell", time = "t", lag_max = 5))
  expect_equal(a$r, b$r, tolerance = 1e-12)
  expect_equal(attr(b, "step"), 300)
  expect_equal(unique(b$lag_time), (-5:5) * 300)
})

test_that("Date times work, with the step in days", {
  d <- sim_pair(n_units = 2, lag = 1)
  d$t <- as.Date("2020-01-01") + d$t
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 3))
  expect_equal(attr(p, "step"), 1)
})

test_that("jitter is tolerated with a message; irregular sampling warns", {
  d <- sim_pair(n_units = 3, lag = 2)
  set.seed(2)
  j <- d
  j$t <- j$t + runif(nrow(j), -0.1, 0.1)
  expect_message(quiet_w <- suppressWarnings(ccf_profiles(j, y ~ x, unit = "cell", time = "t", lag_max = 4)),
                 "within 0.25 of a step")
  ir <- d
  ir$t[ir$cell == "c1"] <- cumsum(c(0, rep(c(1, 1.5), length.out = 59)))
  expect_warning(suppressMessages(ccf_profiles(ir, y ~ x, unit = "cell", time = "t", lag_max = 4)),
                 "not evenly spaced")
  expect_equal(quiet(ccf_grid(ir, "cell", "t"))$status[1], "irregular")
})

test_that("a unit sampled off the step, or every other step, warns", {
  d <- sim_pair(n_units = 4, lag = 2)
  a <- d
  a$t[a$cell == "c1"] <- a$t[a$cell == "c1"] * 1.12
  expect_warning(suppressMessages(ccf_profiles(a, y ~ x, unit = "cell", time = "t", lag_max = 4)),
                 "more than 5% away")
  b <- d
  b$t[b$cell == "c1"] <- b$t[b$cell == "c1"] * 2
  expect_warning(suppressMessages(ccf_profiles(b, y ~ x, unit = "cell", time = "t", lag_max = 4)),
                 "every 2 or more")
})

test_that("time_step is checked and used", {
  d <- sim_pair(n_units = 2, lag = 1)
  expect_error(ccf_grid(d, "cell", "t", time_step = -1), "positive")
  expect_warning(ccf_grid(d, "cell", "t", time_step = 5), "more than twice")
  g <- ccf_grid(d, "cell", "t", time_step = 1)
  expect_equal(attr(g, "step_source"), "given")
  expect_true(all(g$status == "exact"))
})

test_that("near-duplicate time points stop with advice", {
  tt <- c(0, 1e-6, 1, 1 + 1e-6, 2, 2 + 1e-6, 3:10)
  d <- data.frame(u = rep(c("a", "b"), each = length(tt)), t = c(tt, tt), x = rnorm(28), y = rnorm(28))
  expect_error(quiet(ccf_grid(d, "u", "t")), "implausibly small")
})

test_that("POSIXct times work, with the step in seconds", {
  d <- sim_pair(n_units = 2, lag = 2)
  d$t <- as.POSIXct("2024-03-31 00:00:00", tz = "Europe/London") + d$t * 300 + (d$cell == "c2") * 137
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 4))
  expect_equal(attr(p, "step"), 300)
  f <- ccf_features(p)
  expect_equal(f$peak_lag, c(2L, 2L))
  expect_equal(f$peak_time, c(600, 600))
})
