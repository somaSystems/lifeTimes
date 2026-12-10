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
  expect_equal(two$p, (1 + sum(abs(nd - mean(nd)) >= abs(out$observed - mean(nd)))) / 5)
  by_g <- ccf_compare(x$f, x$nul, "peak_r", by = "g", alternative = "less")
  expect_equal(by_g$observed[by_g$g == "q"], 0.5)
  expect_equal(by_g$p[by_g$g == "q"], (1 + sum(c(0.2, 0.6, 0.1, 0.5) <= 0.5)) / 5)
})

test_that("only units in both inputs are compared", {
  x <- fake_pair()
  nul <- x$nul[x$nul$u != "c", ]
  out <- ccf_compare(x$f, nul, "peak_r")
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

test_that("ccf_compare is calibrated when units are independent", {
  # y and x independent within each unit: the observed mean peak_r is a draw
  # from the null distribution, so p should be roughly uniform
  ps <- vapply(1:20, function(s) {
    set.seed(s)
    d <- data.frame(cell = rep(paste0("c", 1:10), each = 40), t = rep(0:39, 10),
                    x = rnorm(400), y = rnorm(400))
    f <- ccf_features(quiet(ccf_profiles(d, y ~ x, unit = "cell", time = "t", lag_max = 4)))
    nul <- quiet(ccf_null(d, y ~ x, unit = "cell", time = "t", lag_max = 4, n_rep = 39, seed = s))
    ccf_compare(f, nul, "r0")$p
  }, numeric(1))
  expect_gt(mean(ps), 0.3)
  expect_lt(mean(ps), 0.7)
  expect_lt(mean(ps <= 0.05), 0.2)
})
