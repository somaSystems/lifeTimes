# Invariants 1 (lag sign) and 2 (swap symmetry)

test_that("x leading y by 3 steps gives a peak at lag +3 (invariant 1)", {
  d <- sim_pair(lag = 3)
  f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 8)))
  expect_true(all(f$peak_lag == 3))
  expect_true(all(f$asym > 0))
})

test_that("y leading x gives a negative peak lag", {
  d <- sim_pair(lag = 2)
  f <- ccf_features(quiet(ccf_profiles(d, x ~ y, unit = "cell", time = "t", lag_max = 8)))
  expect_true(all(f$peak_lag == -2))
  expect_true(all(f$asym < 0))
})

test_that("r(k) matches cor(y(t + k), x(t)) computed by brute force", {
  d <- sim_pair(n_units = 2, lag = 1)
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5))
  u <- d[d$cell == "c1", ]
  got <- p$r[p$cell == "c1"]
  want <- vapply(-5:5, function(k) brute_r(u$y, u$x, k), numeric(1))
  expect_equal(got, want, tolerance = 1e-12)
})

test_that("swapping the pair mirrors the profile exactly (invariant 2)", {
  d <- sim_pair(lag = 2)
  d$y[c(5, 17, 40)] <- NA
  for (m in c("pearson", "ccf")) {
    a <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 6, method = m))
    b <- quiet(ccf_profiles(d, x ~ y, unit = "cell", time = "t", lag_max = 6, method = m))
    for (u in unique(d$cell)) {
      ra <- a$r[a$cell == u]
      rb <- b$r[b$cell == u]
      expect_equal(ra, rev(rb), tolerance = 1e-15, info = m)
      expect_identical(a$n[a$cell == u], rev(b$n[b$cell == u]))
    }
  }
})
