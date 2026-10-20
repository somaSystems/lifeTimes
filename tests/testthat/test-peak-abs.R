# For anticorrelated pairs the signed maximum is meaningless; the per-unit
# table also reports the lag of the largest |CCF| and the signed value there.

s <- shifted_pair(n = 200, k = 2, seed = 21) # X leads Y by 2
d <- rbind(unit_df("anti", t = 1:200, X = s$X, Y = -s$Y),
           unit_df("pos", t = 1:200, X = s$X, Y = s$Y, rep = "r2"))
r <- run_lts(d, list(p = list(y = "Y", x = "X")))
m <- as.data.frame(r$lts_ccf_summaries$lts_singleton_mut_modeMaxCorrLAG)

test_that("anticorrelated pair: lag of max |CCF| is the true lag, with negative sign", {
  a <- m[m$id == "anti", ]
  expect_equal(a$LAGatMaxAbsCCF, 2)
  expect_lt(a$CCFatMaxAbs, -0.9)
  expect_false(a$LAGatMaxCCF == 2) # the signed maximum misses it
})

test_that("positively coupled pair: abs and signed peaks agree", {
  p <- m[m$id == "pos", ]
  expect_equal(p$LAGatMaxAbsCCF, p$LAGatMaxCCF)
  expect_equal(p$CCFatMaxAbs, p$maxCCF)
})
