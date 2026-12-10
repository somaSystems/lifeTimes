# Invariant 9

null_data <- function() {
  d <- sim_pair(n_units = 8, n = 50, lag = 2, seed = 11)
  d$batch <- ifelse(d$cell %in% c("c1", "c2", "c3", "c4"), "b1", "b2")
  d
}

test_that("no unit is paired with itself, and strata are respected", {
  d <- null_data()
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", groups = "batch", lag_max = 5, n_rep = 20, seed = 1))
  expect_false(any(nul$donor == nul$cell))
  b <- setNames(d$batch, d$cell)
  expect_true(all(b[nul$donor] == nul$batch))
  expect_equal(sort(unique(nul$rep)), 1:20)
  expect_true(all(table(nul$rep) == 8))
})

test_that("the null destroys within-unit coupling", {
  d <- null_data()
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 20, seed = 1))
  f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5)))
  expect_gt(mean(abs(f$peak_r)), 0.8)
  expect_lt(mean(abs(nul$peak_r)), 0.5)
})

test_that("a seed reproduces results and restores the caller's RNG state", {
  d <- null_data()
  set.seed(42)
  before <- .Random.seed
  a <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 3, seed = 7))
  expect_identical(.Random.seed, before)
  b <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 3, seed = 7))
  expect_identical(a, b)
})

test_that("donors are length-matched: at least as long, first n points used", {
  d <- null_data()
  short <- d$cell == "c1" & d$t >= 30 # c1 has 30 points, the others 50
  d <- d[!short, ]
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 5, seed = 3))
  expect_true(all(nul$length_matched))
  expect_true(all(nul$n0[nul$cell == "c1"] == 30))
  expect_true(all(nul$n0[nul$cell != "c1"] == 50))
  # expected value by hand: c1's y with the first 30 points of its donor's x
  r1 <- nul[nul$cell == "c1" & nul$rep == 1, ]
  y <- d$y[d$cell == "c1"]
  x <- d$x[d$cell == r1$donor][1:30]
  expect_equal(r1$r0, cor(y, x), tolerance = 1e-12)
})

test_that("with no donor as long, both are cut and flagged with a warning", {
  d <- null_data()
  d <- d[d$cell %in% c("c1", "c2"), ]
  d <- d[!(d$cell == "c2" & d$t >= 30), ]
  expect_warning(nul <- suppressMessages(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5,
                                                  n_rep = 2, seed = 1)), "length_matched = FALSE")
  expect_equal(nul$length_matched[nul$cell == "c1"], c(FALSE, FALSE))
  expect_true(all(nul$n0 == 30))
})

test_that("a unit alone in its stratum is dropped with a warning", {
  d <- null_data()
  d$batch[d$cell == "c8"] <- "solo"
  expect_warning(nul <- suppressMessages(ccf_null(d, y ~ x, unit = "cell", time = "t", groups = "batch",
                                                  lag_max = 5, n_rep = 2, seed = 1)), "alone")
  expect_false("c8" %in% nul$cell)
})

test_that("null lag_max matches the observed profiles", {
  d <- null_data()
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", transform = "diff"))
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", n_rep = 2, seed = 1, transform = "diff"))
  expect_identical(attr(nul, "lag_max"), attr(p, "lag_max"))
  expect_error(ccf_null(d, y ~ x, unit = "cell", time = "t", lagmax = 3), "must be named")
})
