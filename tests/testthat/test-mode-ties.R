# Mode-lag ties are broken from the data, so results do not depend on unit IDs.

make_tied <- function(ids) {
  lags <- c(1, 4, 4, 1, 6, 2)                      # group A: lags 1, 4, 4, 1 (tie); group B: 6, 2 (tie)
  cond <- c("A", "A", "A", "A", "B", "B")
  do.call(rbind, lapply(seq_along(lags), function(i) {
    s <- shifted_pair(150, lags[i], seed = 800 + i)
    unit_df(ids[i], t = 1:150, X = s$X, Y = s$Y, cond = cond[i])
  }))
}
pair <- list(p = list(y = "Y", x = "X"))
r1 <- run_lts(make_tied(c("a", "b", "c", "d", "e", "f")), pair)
r2 <- run_lts(make_tied(c("f", "c", "e", "a", "d", "b")), pair) # same data, permuted IDs

grp <- function(r) {
  g <- as.data.frame(r$lts_ccf_summaries$lts_catGroups_summ_modeMaxCorrLAG)
  g[order(g$cond), ]
}

test_that("group mode lag and mean CCF at mode do not depend on unit IDs", {
  expect_equal(grp(r1)$catGroups_ModeLAGatMax, grp(r2)$catGroups_ModeLAGatMax)
  expect_equal(grp(r1)$catGroups_mean_corr_atModeLAG, grp(r2)$catGroups_mean_corr_atModeLAG)
  expect_equal(r1$lts_clust_outputs$clust_matrix, r2$lts_clust_outputs$clust_matrix)
})

test_that("ties go to the lag with the highest mean CCF across the group, and are counted", {
  g <- grp(r1)
  cc <- ccf_table(r1)
  mA <- vapply(c(1, 4), function(L) mean(cc$theCCF[cc$cond == "A" & cc$theLAG == L]), numeric(1))
  expect_equal(g$catGroups_ModeLAGatMax[g$cond == "A"], c(1, 4)[which.max(mA)])
  expect_equal(g$catGroups_ModeLAG_ties, c(2L, 2L))
})

test_that("unit-level mode lag is ID-independent too", {
  s1 <- as.data.frame(r1$lts_ccf_summaries$lts_singleton_summ_modeMaxCorrLAG)
  s2 <- as.data.frame(r2$lts_ccf_summaries$lts_singleton_summ_modeMaxCorrLAG)
  expect_equal(s1$allDataModeLag, s2$allDataModeLag)
  expect_equal(s1$allDataModeLag_ties, 2L) # lags 1 and 4 each twice
})
