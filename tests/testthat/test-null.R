# Invariant 9

null_data <- function(n_units = 8) {
  d <- sim_pair(n_units = n_units, n = 50, lag = 2, seed = 11)
  d$batch <- ifelse(d$cell %in% paste0("c", 1:(n_units / 2)), "b1", "b2")
  d
}

test_that("x is permuted within strata: each donor used once per stratum and replicate", {
  d <- null_data(12)
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", groups = "batch", lag_max = 5, n_rep = 30, seed = 1))
  b <- setNames(d$batch, d$cell)
  expect_true(all(b[nul$donor] == nul$batch))
  for (rp in 1:30) {
    r <- nul[nul$rep == rp, ]
    expect_setequal(r$donor, r$cell)
    expect_false(anyDuplicated(r$donor) > 0)
  }
  expect_identical(nul$self, nul$donor == nul$cell)
  # identity is allowed: about 1 self-pairing per stratum and replicate
  expect_gt(mean(nul$self), 0.05)
  expect_lt(mean(nul$self), 0.35)
})

test_that("a self-pairing reproduces the observed features exactly", {
  d <- null_data()
  f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5)))
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 20, seed = 2))
  s <- nul[nul$self, ]
  expect_gt(nrow(s), 0)
  m <- merge(s, f, by = c("cell", "pair"))
  expect_equal(m$peak_r.x, m$peak_r.y, tolerance = 0)
  expect_equal(m$asym.x, m$asym.y, tolerance = 0)
})

test_that("permuted pairs are aligned on real time and use the shared range", {
  d <- null_data()
  d$t[d$cell == "c2"] <- d$t[d$cell == "c2"] + 20 # c2 starts 20 steps later
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 40, seed = 3))
  r <- nul[nul$cell == "c1" & nul$donor == "c2", ][1, ]
  expect_equal(r$n_overlap, 30L)
  # by hand: c1's y and c2's x at the same times t = 20..49
  y <- d$y[d$cell == "c1" & d$t %in% 20:49]
  x <- d$x[d$cell == "c2" & d$t %in% 20:49]
  expect_equal(r$r0, cor(y, x), tolerance = 1e-12)
  r2 <- nul[nul$cell == "c2" & nul$donor == "c3", ][1, ]
  y2 <- d$y[d$cell == "c2" & d$t %in% 20:49]
  x2 <- d$x[d$cell == "c3" & d$t %in% 20:49]
  expect_equal(r2$r0, cor(y2, x2), tolerance = 1e-12)
})

test_that("a shared driver with offset starts is kept in the null", {
  set.seed(5)
  drv <- as.numeric(arima.sim(list(ar = 0.9), 300))
  d <- do.call(rbind, lapply(1:10, function(u) {
    tt <- sample(0:60, 1) + 0:199
    data.frame(cell = paste0("c", u), t = tt, x = drv[tt + 1] + rnorm(200), y = drv[tt + 1] + rnorm(200))
  }))
  f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5)))
  expect_warning(nul <- suppressMessages(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5,
                                                  n_rep = 39, seed = 1)), "different time ranges")
  cmp <- quiet(ccf_compare(f, nul, "r0"))
  expect_lt(abs(cmp$observed - cmp$null_mean), 0.1) # index alignment gave a null mean near 0
  # cropped to the common window, the test is exact
  dc <- d[d$t >= 60 & d$t <= 199, ]
  fc <- ccf_features(quiet(ccf_profiles(dc, y ~ x, unit = "cell", time = "t", lag_max = 5)))
  expect_no_warning(nc <- suppressMessages(ccf_null(dc, y ~ x, unit = "cell", time = "t", lag_max = 5,
                                                    n_rep = 39, seed = 1)))
  expect_gt(ccf_compare(fc, nc, "r0")$p, 0.05)
})

test_that("the null removes genuine within-unit coupling", {
  d <- null_data()
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 20, seed = 1))
  f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5)))
  expect_gt(mean(abs(f$peak_r)), 0.8)
  expect_lt(mean(abs(nul$peak_r[!nul$self])), 0.5)
  cmp <- ccf_compare(f, nul, "peak_r", alternative = "greater")
  expect_equal(cmp$p, 1 / 21)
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

test_that("multi-column units are permuted as units", {
  d <- null_data()
  d$well <- ifelse(d$cell %in% c("c1", "c2", "c3", "c4"), "w1", "w2")
  d$cell <- ifelse(d$well == "w1", d$cell, paste0("c", as.integer(sub("c", "", d$cell)) - 4))
  nul <- quiet(ccf_null(d, y ~ x, unit = c("well", "cell"), time = "t", lag_max = 5, n_rep = 5, seed = 1))
  expect_true(all(grepl("^w[12] / c[1-4]$", nul$donor)))
  expect_identical(nul$self, nul$donor == paste(nul$well, "/", nul$cell))
  expect_true(all(table(nul$rep) == 8))
})

test_that("small strata, lone units and short overlaps warn", {
  d <- null_data()
  d$batch[d$cell == "c8"] <- "solo"
  expect_warning(nul <- quiet_but("alone", ccf_null(d, y ~ x, unit = "cell", time = "t", groups = "batch",
                                                   lag_max = 5, n_rep = 2, seed = 1)), "alone")
  expect_false("c8" %in% nul$cell)
  expect_warning(quiet_but("strata of 2 to 4", ccf_null(d, y ~ x, unit = "cell", time = "t", groups = "batch",
                                                       lag_max = 5, n_rep = 2, seed = 1)), "strata of 2 to 4")
  e <- null_data()
  e$t <- e$t + c(c1 = 0, c2 = 45, c3 = 0, c4 = 45, c5 = 0, c6 = 45, c7 = 0, c8 = 45)[e$cell]
  expect_warning(quiet_but("left out", ccf_null(e, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 5,
                                               seed = 1)), "left out")
})

test_that("null lag_max and settings match the observed profiles", {
  d <- null_data()
  p <- quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", transform = "diff"))
  nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", n_rep = 2, seed = 1, transform = "diff"))
  expect_identical(attr(nul, "lag_max"), attr(p, "lag_max"))
  expect_identical(attr(nul, "transform"), "diff")
  expect_error(ccf_null(d, y ~ x, unit = "cell", time = "t", lagmax = 3), "must be named")
  f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5)))
  n2 <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 5, n_rep = 2, seed = 1, method = "ccf"))
  expect_error(ccf_compare(f, n2), "different method")
})

test_that("a unit that cannot take part does not remove its pair or stratum", {
  d <- null_data(10)
  d$z <- d$x + rnorm(nrow(d))
  d$x[d$cell == "c3"][-(1:6)] <- NA # c3 is dropped from y ~ x by min_obs
  f <- ccf_features(quiet(ccf_profiles(d, list(y ~ x, y ~ z), unit = "cell", time = "t", lag_max = 5)))
  nul <- quiet(ccf_null(d, list(y ~ x, y ~ z), unit = "cell", time = "t", lag_max = 5, n_rep = 30, seed = 1))
  expect_false(any(nul$cell == "c3" & nul$pair == "y ~ x"))
  expect_false(any(nul$donor == "c3" & nul$pair == "y ~ x"))
  expect_true(all(table(nul$rep[nul$pair == "y ~ x"]) == 9))
  cmp <- ccf_compare(f, nul, "peak_r")
  expect_equal(cmp$pair, c("y ~ x", "y ~ z"))
  expect_equal(cmp$n_units, c(9L, 10L))
})

test_that("the compared unit set does not depend on n_rep or the seed", {
  d <- null_data(12)
  d <- d[!(d$cell == "c2" & d$t > 15), ] # c2: 16 points, usable
  d <- d[!(d$cell == "c1" & d$t > 8), ]  # c1: 9 points, below min_obs
  a <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 3, n_rep = 3, seed = 1))
  b <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 3, n_rep = 40, seed = 9))
  expect_setequal(unique(a$cell), unique(b$cell))
})

test_that("units with little time overlap are excluded before drawing, with a warning", {
  d <- null_data(8)
  d$t[d$cell == "c8"] <- d$t[d$cell == "c8"] + 45 # shares 5 time points with the others
  expect_warning(nul <- quiet_but("share fewer than", ccf_null(d, y ~ x, unit = "cell", time = "t",
                                                             lag_max = 3, n_rep = 5, seed = 1)),
                 "1 \\(unit, pair\\) are left out of the null")
  expect_false("c8" %in% c(nul$cell, nul$donor))
})

test_that("a minority of offset units triggers the time-range warning", {
  d <- null_data(10)
  d$t[d$cell %in% c("c1", "c2")] <- d$t[d$cell %in% c("c1", "c2")] + 25
  expect_warning(quiet_but("different time ranges", ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 3,
                                                           n_rep = 10, seed = 1)), "different time ranges")
})

test_that("irregular units and sub-step offsets are handled with warnings", {
  d <- null_data(8)
  d$t[d$cell == "c1"] <- cumsum(c(0, rep(c(1, 1.6), length.out = 49)))
  expect_warning(nul <- quiet_but("irregularly", ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 3,
                                                        n_rep = 3, seed = 1)), "irregularly sampled")
  expect_false("c1" %in% c(nul$cell, nul$donor))
  e <- null_data(8)
  e$t[e$cell == "c2"] <- e$t[e$cell == "c2"] + 0.4
  expect_warning(quiet_but("quarter step", ccf_null(e, y ~ x, unit = "cell", time = "t", lag_max = 3,
                                                  n_rep = 3, seed = 1, time_step = 1)), "quarter step")
})

test_that("missing values in strata are an error", {
  d <- null_data()
  d$batch[d$cell == "c1"] <- NA
  expect_error(quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", strata = "batch")), "missing values")
})
