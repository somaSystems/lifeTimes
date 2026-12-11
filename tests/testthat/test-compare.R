fake_pair <- function() {
  f <- data.frame(u = c("a", "b", "c"), g = c("p", "p", "q"), pair = "y ~ x", y = "y", x = "x",
                  peak_r = c(0.6, 0.8, 0.5), stringsAsFactors = FALSE)
  attr(f, "unit") <- "u"
  attr(f, "lag_max") <- 4L
  nul <- data.frame(u = rep(c("a", "b", "c"), 4), g = rep(c("p", "p", "q"), 4), pair = "y ~ x",
                    peak_r = c(0.1, 0.3, 0.2,  0.2, 0.2, 0.6,  0.9, 0.7, 0.1,  0.0, 0.4, 0.5),
                    rep = rep(1:4, each = 3), stringsAsFactors = FALSE)
  attr(nul, "unit") <- "u"
  attr(nul, "lag_max") <- 4L
  list(f = f, nul = nul)
}

test_that("ccf_compare computes observed, null summaries and p by hand", {
  x <- fake_pair()
  out <- ccf_compare(x$f, x$nul, "peak_r", alternative = "greater")
  nd <- c(mean(c(0.1, 0.3, 0.2)), mean(c(0.2, 0.2, 0.6)), mean(c(0.9, 0.7, 0.1)), mean(c(0.0, 0.4, 0.5)))
  expect_equal(out$observed, mean(c(0.6, 0.8, 0.5)))
  expect_equal(out$null_mean, mean(nd))
  expect_equal(out$null_sd, sd(nd))
  expect_equal(out$p, (1 + sum(nd >= out$observed)) / 5)
  expect_equal(out$n_rep, 4L)
  two <- ccf_compare(x$f, x$nul, "peak_r")
  mc <- mean(c(out$observed, nd)) # centre includes the observed
  expect_equal(two$p, (1 + sum(abs(nd - mc) >= abs(out$observed - mc))) / 5)
  by_g <- ccf_compare(x$f, x$nul, "peak_r", by = "g", alternative = "less")
  expect_equal(by_g$observed[by_g$g == "q"], 0.5)
  expect_equal(by_g$p[by_g$g == "q"], (1 + sum(c(0.2, 0.6, 0.1, 0.5) <= 0.5)) / 5)
})

test_that("only units in both inputs are compared", {
  x <- fake_pair()
  nul <- x$nul[x$nul$u != "c", ]
  expect_warning(out <- ccf_compare(x$f, nul, "peak_r"), "1 \\(unit, pair\\) are left out")
  expect_equal(out$n_units, 2L)
  expect_equal(out$observed, 0.7)
})

test_that("ccf_compare checks its inputs", {
  x <- fake_pair()
  expect_error(ccf_compare(x$f, x$nul, "nope"), "numeric feature")
  bad <- x$nul
  attr(bad, "lag_max") <- 5L
  expect_error(ccf_compare(x$f, bad), "different lag_max")
  expect_error(ccf_compare(x$f, x$nul, by = "zz"), "not in both")
})

test_that("ccf_compare is calibrated with small strata and unequal lengths", {
  skip_on_cran()
  sim <- function(s, lens, strata) {
    set.seed(s)
    d <- do.call(rbind, lapply(seq_along(lens), function(u) {
      data.frame(cell = paste0("c", u), t = seq_len(lens[u]), x = rnorm(lens[u]), y = rnorm(lens[u]),
                 s = strata[u])
    }))
    f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", groups = "s", lag_max = 4)))
    nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", groups = "s", lag_max = 4, n_rep = 39, seed = s))
    ccf_compare(f, nul, "r0")$p
  }
  p1 <- vapply(1:60, sim, numeric(1), lens = rep(40, 9), strata = rep(1:3, each = 3))
  p2 <- vapply(1:60, sim, numeric(1), lens = seq(25, 80, by = 5), strata = rep(1, 12))
  # 120 tests at alpha 0.05: expect ~6 rejections; the old null gave ~25
  expect_lt(mean(c(p1, p2) <= 0.05), 0.11)
  expect_gt(mean(c(p1, p2)), 0.35)
})

test_that("only units present in every replicate are compared", {
  x <- fake_pair()
  nul <- x$nul[!(x$nul$u == "a" & x$nul$rep == 2), ]
  expect_warning(out <- ccf_compare(x$f, nul, "peak_r"), "left out")
  expect_equal(out$n_units, 2L)
  expect_equal(out$n_rep, 4L)
})

test_that("z is NA when the null has no spread", {
  x <- fake_pair()
  x$nul$peak_r <- 0.3
  out <- ccf_compare(x$f, x$nul, "peak_r")
  expect_true(is.na(out$z))
  expect_equal(out$p, 1 / 5)
})

test_that("two-sided p centres on the observed and the replicates together", {
  f <- data.frame(u = "a", pair = "y ~ x", peak_r = 1)
  attr(f, "unit") <- "u"
  nul <- data.frame(u = "a", pair = "y ~ x", peak_r = c(0, 0.5, 0.5, 0.95), rep = 1:4)
  attr(nul, "unit") <- "u"
  # centre (1 + 0 + 0.5 + 0.5 + 0.95) / 5 = 0.59: |0 - 0.59| >= |1 - 0.59|, one replicate as extreme
  expect_equal(ccf_compare(f, nul, "peak_r")$p, 2 / 5)
})
