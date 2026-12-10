# Invariant 3

test_that("outputs do not depend on input row order", {
  d <- sim_pair(n_units = 5, lag = 2)
  d$x[c(4, 77)] <- NA
  set.seed(9)
  s <- d[sample(nrow(d)), ]
  a <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", groups = "trt", lag_max = 6))
  b <- quiet(ccf_profiles(s, y ~ x, unit = "cell", time = "t", groups = "trt", lag_max = 6))
  expect_identical(as.data.frame(a), as.data.frame(b))
  expect_identical(ccf_features(a), ccf_features(b))
  na <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", groups = "trt", lag_max = 6, n_rep = 3, seed = 4))
  nb <- quiet(ccf_null(s, y ~ x, unit = "cell", time = "t", groups = "trt", lag_max = 6, n_rep = 3, seed = 4))
  expect_identical(na, nb)
})
