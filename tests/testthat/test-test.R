# ccf_test(): expected values computed here with stats::t.test, not by the package

test_that("the paired test matches a paired t-test on Fisher z", {
  set.seed(3)
  d <- data.frame(yr = rep(1:20, 2), season = rep(c("winter", "summer"), each = 20),
                  r = c(tanh(rnorm(20, 0.9, 0.2)), tanh(rnorm(20, 0.6, 0.2))))
  res <- ccf_test(d, "r", contrast = "season", levels = c("winter", "summer"), pair_by = "yr", n_perm = 999, seed = 1)
  tt <- t.test(atanh(d$r[1:20]), atanh(d$r[21:40]), paired = TRUE)
  expect_equal(res$p_t, tt$p.value)
  expect_equal(res$estimate, unname(tt$estimate))
  expect_equal(c(res$conf_low, res$conf_high), as.numeric(tt$conf.int))
  expect_equal(res$n1, 20L)
  expect_lt(res$p_perm, 0.01)
  expect_equal(res$mean1, tanh(mean(atanh(d$r[1:20]))))
  expect_s3_class(res, "ccf_test")
  expect_output(print(res), "paired by yr")
})

test_that("incomplete pairs are dropped and repeated rows are averaged", {
  d <- data.frame(yr = c(1, 1, 2, 2, 3, 3, 4), g = c("a", "b", "a", "b", "a", "b", "a"),
                  r = c(.5, .2, .6, .2, .4, .2, .9))
  res <- ccf_test(d, "r", "g", pair_by = "yr", transform = "none", n_perm = 99, seed = 1)
  expect_equal(res$n1, 3L)
  expect_equal(res$estimate, mean(c(.3, .4, .2)))
})

test_that("repeated measurements count once per unit", {
  set.seed(4)
  d <- data.frame(river = rep(paste0("r", 1:10), each = 30), gw = rep(c(TRUE, FALSE), each = 150),
                  r = tanh(rnorm(300, rep(rnorm(10, 0.5, 0.3), each = 30), 0.1)))
  res <- ccf_test(d, "r", "gw", unit = "river", n_perm = 999, seed = 1)
  expect_equal(c(res$n1, res$n2), c(5L, 5L))
  z <- tapply(atanh(d$r), d$river, mean)
  gw <- tapply(d$gw, d$river, `[`, 1)
  expect_equal(res$p_t, t.test(z[!gw], z[gw])$p.value)
})

test_that("shuffling within blocks removes a difference that is only between blocks", {
  # the label is nearly confounded with the block, and the value depends on the block only
  set.seed(5)
  blk <- rep(1:6, each = 10)
  gw <- c(rep(c(rep(TRUE, 9), FALSE), 3), rep(c(TRUE, rep(FALSE, 9)), 3))
  v <- rep(c(1, 1, 1, -1, -1, -1), each = 10) * 0.5 + rnorm(60, 0, 0.1)
  d <- data.frame(blk = blk, gw = gw, r = tanh(v))
  naive <- ccf_test(d, "r", "gw", levels = c("TRUE", "FALSE"), n_perm = 999, seed = 1)
  within <- ccf_test(d, "r", "gw", levels = c("TRUE", "FALSE"), block = "blk", n_perm = 999, seed = 1)
  expect_lt(naive$p_perm, 0.01)
  expect_gt(within$p_perm, 20 * naive$p_perm)
})

test_that("bad inputs are refused", {
  d <- data.frame(g = c("a", "b", "c"), r = c(.1, .2, .3), u = 1:3)
  expect_error(ccf_test(d, "r", "g"), "exactly two levels")
  expect_error(ccf_test(d, "nope", "g"), "not found")
  d2 <- data.frame(g = rep(c("a", "b"), 3), r = c(.1, .2, .3, .4, .5, .6), u = c(1, 1, 2, 2, 3, 3))
  expect_error(ccf_test(d2, "r", "g", unit = "u"), "pair_by")
  expect_error(ccf_test(data.frame(g = rep(c("a", "b"), 2), r = c(2, 3, 4, 5)), "r", "g"), "transform")
  const <- ccf_test(data.frame(y = rep(1:3, 2), g = rep(c("a", "b"), each = 3), r = c(.5, .6, .7, .2, .3, .4)),
                    "r", "g", pair_by = "y", transform = "none", n_perm = 9, seed = 1)
  expect_true(is.na(const$p_t))
})

test_that("ccf_test works on ccf_features output", {
  p <- quiet(ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                          groups = c("catchment", "season", "year"), lag_max = 5))
  f <- ccf_features(p)
  res <- ccf_test(f[f$catchment == "Ash at Mardock", ], "peak_r", "season", levels = c("winter", "summer"),
                  pair_by = "year", n_perm = 199, seed = 1)
  expect_gt(res$n1, 10)
  expect_true(is.finite(res$p_t))
})

test_that("peak_r warns when peaks are scattered across lags, not when they agree", {
  set.seed(6)
  d <- data.frame(yr = rep(1:20, 2), season = rep(c("winter", "summer"), each = 20),
                  peak_r = c(runif(20, 0.6, 0.8), runif(20, -0.3, 0.3)),
                  peak_lag = c(sample(0:1, 20, TRUE), sample(-10:10, 20, TRUE)))
  attr(d, "lag_max") <- 10
  expect_warning(ccf_test(d, "peak_r", "season", pair_by = "yr", n_perm = 9, seed = 1), "'summer' looks like noise")
  d$peak_lag[21:40] <- sample(1:2, 20, TRUE)
  expect_no_warning(ccf_test(d, "peak_r", "season", pair_by = "yr", n_perm = 9, seed = 1))
})
