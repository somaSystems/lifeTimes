# "Portions" are fractions of units, not of CCF rows.

mk <- function(id, rep, seed) { s <- shifted_pair(80, 1, seed); unit_df(id, t = 1:80, X = s$X, Y = s$Y, rep = rep) }
dp <- rbind(mk("u1", "r1", 51), mk("u2", "r1", 52), mk("u3", "r2", 53))
rp <- run_lts(dp, list(p = list(y = "Y", x = "X")))
po <- as.data.frame(rp$lts_ccf_summaries$lts_catGroups_portions)

test_that("portion counts are numbers of units", {
  expect_equal(unique(po$n_cat1), 3)
  expect_equal(po$n_cat2_per_cat1[po$rep == "r1"], 2)
  expect_equal(po$n_cat2_per_cat1[po$rep == "r2"], 1)
  expect_equal(po$cat2_portion[po$rep == "r1"], 2 / 3)
})
