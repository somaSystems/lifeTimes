# remove_shared: regress each unit on the leave-one-out mean of its stratum

# A shared stimulus s(t) per well drives x and y in every cell. Cells with
# coupled = TRUE also have their own x -> y coupling at lag 2 (y(t) gets the
# cell's private x(t - 2)).
sim_shared <- function(n_wells = 3, n_cells = 8, n = 200, seed = 2) {
  set.seed(seed)
  do.call(rbind, lapply(seq_len(n_wells), function(w) {
    s <- as.numeric(stats::filter(rnorm(n), 0.6, method = "recursive"))
    do.call(rbind, lapply(seq_len(n_cells), function(k) {
      coupled <- k <= n_cells / 2
      px <- rnorm(n) # the cell's own x
      x <- runif(1, 0.8, 1.2) * s + px
      y <- runif(1, 0.8, 1.2) * s + rnorm(n, sd = 0.7) + if (coupled) c(0, 0, px[seq_len(n - 2)]) else 0
      data.frame(cell = paste0("w", w, "c", k), well = paste0("w", w), coupled = coupled,
                 t = seq_len(n), x = x, y = y, stringsAsFactors = FALSE)
    }))
  }))
}

test_that("remove_shared = NULL gives the same profiles as before", {
  d <- sim_pair()
  a <- ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5)
  b <- ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 5, remove_shared = NULL)
  expect_identical(a, b)
  expect_null(attr(a, "shared"))
  expect_false(any(grepl("shared", names(ccf_features(a)))))
})

test_that("removing the shared stimulus keeps only the cells' own coupling", {
  d <- sim_shared()
  raw <- ccf_features(ccf_profiles(d, y ~ x, unit = "cell", time = "t", groups = c("well", "coupled"), lag_max = 5))
  adj <- ccf_features(ccf_profiles(d, y ~ x, unit = "cell", time = "t", groups = c("well", "coupled"), lag_max = 5,
                                   remove_shared = "well"))
  # raw: the shared stimulus gives a lag-0 peak in every cell
  expect_true(all(raw$peak_lag[!raw$coupled] == 0))
  expect_true(all(raw$r0 > 0.3))
  # after removal: coupled cells peak at lag 2, the others have no coupling left
  expect_true(all(adj$peak_lag[adj$coupled] == 2))
  expect_true(all(adj$peak_r[adj$coupled] > 0.3))
  expect_true(all(abs(adj$r0) < 0.25))
  expect_true(all(abs(adj$peak_r[!adj$coupled]) < 0.3))
  # the shared part is reported
  expect_equal(adj$shared_r0, adj$raw_r0 - adj$r0)
  expect_equal(adj$raw_r0, raw$r0[match(adj$cell, raw$cell)])
  expect_true(all(adj$shared_r2_x > 0.3 & adj$shared_r2_x < 0.95))
  expect_true(all(adj$shared_beta_x > 0.5 & adj$shared_beta_x < 1.6))
})

test_that("the residual is the regression on the leave-one-out mean, computed by hand", {
  d <- sim_shared(n_wells = 1, n_cells = 4, n = 60)
  p <- ccf_profiles(d, y ~ x, unit = "cell", time = "t", groups = "well", lag_max = 3, remove_shared = "well")
  X <- sapply(split(d$x, d$cell), identity)
  loo <- (rowSums(X) - X[, "w1c1"]) / 3
  fit <- lm(X[, "w1c1"] ~ loo)
  sh <- attr(p, "shared")
  row <- sh[sh$cell == "w1c1" & sh$variable == "x", ]
  expect_equal(row$shared_r2, summary(fit)$r.squared)
  expect_equal(row$shared_beta, unname(coef(fit)[2]))
  Y <- sapply(split(d$y, d$cell), identity)
  ry <- resid(lm(Y[, "w1c1"] ~ I((rowSums(Y) - Y[, "w1c1"]) / 3)))
  expect_equal(p$r[p$cell == "w1c1" & p$lag == 1], brute_r(ry, resid(fit), 1))
})

test_that("strata with fewer than 3 units warn and give NA", {
  d <- sim_shared(n_wells = 2, n_cells = 4)
  d <- d[!(d$well == "w2" & d$cell %in% c("w2c3", "w2c4")), ]
  expect_warning(quiet_but("fewer than 3 units", p <- ccf_profiles(d, y ~ x, unit = "cell", time = "t",
                 groups = "well", lag_max = 3, remove_shared = "well")), "fewer than 3 units")
  expect_false(any(p$well == "w2"))
})

test_that("the null works with remove_shared and compare checks it", {
  d <- sim_shared(n_wells = 2, n_cells = 6, n = 120)
  f <- ccf_features(ccf_profiles(d, y ~ x, unit = "cell", time = "t", groups = c("well", "coupled"), lag_max = 4,
                                 remove_shared = "well"))
  nul <- ccf_null(d, y ~ x, unit = "cell", time = "t", groups = c("well", "coupled"), strata = "well",
                  lag_max = 4, remove_shared = "well", n_rep = 9, seed = 1)
  expect_identical(attr(nul, "remove_shared"), "well")
  expect_lt(abs(mean(nul$r0[!nul$self])), 0.1)
  cmp <- ccf_compare(f, nul, "peak_r")
  expect_gt(cmp$observed, cmp$null_mean)
  nul0 <- ccf_null(d, y ~ x, unit = "cell", time = "t", groups = c("well", "coupled"), strata = "well",
                   lag_max = 4, n_rep = 3, seed = 1)
  expect_error(ccf_compare(f, nul0, "peak_r"), "remove_shared")
})

test_that("remove_shared survives subsetting and printing", {
  d <- sim_shared(n_wells = 1, n_cells = 5, n = 80)
  p <- ccf_profiles(d, y ~ x, unit = "cell", time = "t", groups = "well", lag_max = 3, remove_shared = "well")
  q <- p[p$cell != "w1c1", ]
  expect_identical(attr(q, "remove_shared"), "well")
  expect_false(is.null(attr(q, "shared")))
  expect_output(print(p), "median R\\^2")
  expect_error(ccf_profiles(d, y ~ x, unit = "cell", time = "t", remove_shared = "nope"), "not found")
})
