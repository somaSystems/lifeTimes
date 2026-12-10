# Invariant 4

test_that("a unit is the combination of several unit columns", {
  d1 <- sim_pair(n_units = 2, lag = 1, seed = 1)
  d2 <- sim_pair(n_units = 2, lag = 4, seed = 2)
  d1$well <- "w1"
  d2$well <- "w2"
  d <- rbind(d1, d2) # cell IDs c1, c2 repeat across wells
  expect_error(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t")), "more than once")
  f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = c("well", "cell"), time = "t", lag_max = 6)))
  expect_equal(nrow(f), 4)
  expect_equal(f$peak_lag[f$well == "w1"], c(1L, 1L))
  expect_equal(f$peak_lag[f$well == "w2"], c(4L, 4L))
})

test_that("groups must be constant within a unit", {
  d <- sim_pair(n_units = 2)
  d$trt[d$cell == "c1"][1:5] <- "B"
  expect_error(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", groups = "trt")), "not constant within unit")
})

test_that("missing unit or time values are errors", {
  d <- sim_pair(n_units = 2)
  d1 <- d
  d1$cell[3] <- NA
  expect_error(ccf_profiles(d1, y ~ x, unit = "cell", time = "t"), "missing values")
  d2 <- d
  d2$t[3] <- NA
  expect_error(ccf_profiles(d2, y ~ x, unit = "cell", time = "t"), "non-finite")
  d3 <- d
  d3$t <- as.character(d3$t)
  expect_error(ccf_profiles(d3, y ~ x, unit = "cell", time = "t"), "numeric, Date")
})
