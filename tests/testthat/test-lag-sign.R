# Lag-sign convention: for a pair (y, x) the CCF at lag k is cor(y[t+k], x[t]).
# A peak at a positive lag means x leads y.

s <- shifted_pair(n = 200, k = 3, seed = 1) # X leads Y by 3
d <- unit_df("u1", t = 1:200, X = s$X, Y = s$Y)

test_that("named pair (y, x): peak at +k when x leads y", {
  r <- run_lts(d, list(p = list(y = "Y", x = "X")))
  expect_equal(peak_lag(r, "u1"), 3)
})

test_that("named pair is matched by name, not position", {
  r1 <- run_lts(d, list(p = list(y = "Y", x = "X")))
  r2 <- run_lts(d, list(p = list(x = "X", y = "Y")))
  expect_equal(peak_lag(r2, "u1"), 3)
  expect_equal(ccf_table(r1)$theCCF, ccf_table(r2)$theCCF)
})

test_that("unnamed pair: first element is y, second is x", {
  r <- run_lts(d, list(p = list("Y", "X")))
  expect_equal(peak_lag(r, "u1"), 3)
})

test_that("swapping y and x mirrors the CCF exactly", {
  r_yx <- ccf_table(run_lts(d, list(p = list(y = "Y", x = "X"))))
  r_xy <- ccf_table(run_lts(d, list(p = list(y = "X", x = "Y"))))
  expect_equal(r_xy$theLAG, r_yx$theLAG)
  expect_equal(r_xy$theCCF, rev(r_yx$theCCF))
  expect_equal(r_xy$theLAG[which.max(r_xy$theCCF)], -3)
})

test_that("feature label reads 'y versus x'", {
  r <- run_lts(d, list(p = list(x = "X", y = "Y")))
  expect_equal(levels(droplevels(ccf_table(r)$theFeature)), "Y \n versus \n X")
})

test_that("CCF values equal stats::ccf(y, x)", {
  r <- run_lts(d, list(p = list(y = "Y", x = "X")))
  ref <- stats::ccf(d$Y, d$X, lag.max = 10, plot = FALSE)
  expect_equal(ccf_table(r)$theCCF, as.numeric(ref$acf))
  expect_equal(ccf_table(r)$theLAG, as.numeric(ref$lag))
})
