# "mean correlation at the mode lag" must be the mean CCF AT the mode lag.
# Before 0.1.1 it was the mean of each unit's own maximum (at its own lag).

lags_A <- c(3, 3, 1)
lags_B <- c(5, 5, 5)
units <- c(
  Map(function(k, i) { s <- shifted_pair(150, k, seed = 300 + i)
                       unit_df(paste0("a", i), t = 1:150, X = s$X, Y = s$Y, cond = "A") },
      lags_A, seq_along(lags_A)),
  Map(function(k, i) { s <- shifted_pair(150, k, seed = 400 + i)
                       unit_df(paste0("b", i), t = 1:150, X = s$X, Y = s$Y, cond = "B") },
      lags_B, seq_along(lags_B))
)
dm <- do.call(rbind, units)
rm_ <- run_lts(dm, list(p = list(y = "Y", x = "X")))
cc <- ccf_table(rm_)
grp <- as.data.frame(rm_$lts_ccf_summaries$lts_catGroups_summ_modeMaxCorrLAG)

test_that("group mode lag is the most frequent per-unit peak lag", {
  expect_equal(grp$catGroups_ModeLAGatMax[grp$cond == "A"], 3)
  expect_equal(grp$catGroups_ModeLAGatMax[grp$cond == "B"], 5)
})

test_that("catGroups_mean_corr_atModeLAG is the mean CCF at the group's mode lag", {
  want <- mean(cc$theCCF[cc$cond == "A" & cc$theLAG == 3])
  expect_equal(grp$catGroups_mean_corr_atModeLAG[grp$cond == "A"], want)
})

test_that("the old quantity is kept as catGroups_mean_maxCCF, and differs here", {
  unit_max <- tapply(cc$theCCF[cc$cond == "A"], cc$id[cc$cond == "A"], max)
  expect_equal(grp$catGroups_mean_maxCCF[grp$cond == "A"], mean(unit_max))
  # unit a3 peaks at lag 1, so its CCF at lag 3 is far below its own maximum
  expect_gt(grp$catGroups_mean_maxCCF[grp$cond == "A"] - grp$catGroups_mean_corr_atModeLAG[grp$cond == "A"], 0.1)
})

test_that("unit-level mode-lag summary follows the same definitions", {
  s <- as.data.frame(rm_$lts_ccf_summaries$lts_singleton_summ_modeMaxCorrLAG)
  expect_equal(s$allDataModeLag, 5) # 3 x lag 5, 2 x lag 3, 1 x lag 1
  expect_equal(s$mean_corr_at_allDataModeLag, mean(cc$theCCF[cc$theLAG == 5]))
  expect_equal(s$mean_maxCCF, mean(tapply(cc$theCCF, cc$id, max)))
})

test_that("default clustering uses the mean CCF at the mode lag (computed independently)", {
  m <- rm_$lts_clust_outputs$clust_matrix
  expect_equal(unname(m[1, "A"]), mean(cc$theCCF[cc$cond == "A" & cc$theLAG == 3]))
  expect_equal(unname(m[1, "B"]), mean(cc$theCCF[cc$cond == "B" & cc$theLAG == 5]))
})
