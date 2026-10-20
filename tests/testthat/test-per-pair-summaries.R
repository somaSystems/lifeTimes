# Unit-level ("singleton") summaries must be computed per unit AND per
# variable pair. Before 0.1.1 they were grouped by unit only, so several
# pairs were pooled into one number per unit.

make_two_pair_data <- function() {
  units <- lapply(1:4, function(i) {
    s <- shifted_pair(n = 150, k = 3, seed = 100 + i)
    set.seed(200 + i)
    unit_df(paste0("c", i), t = 1:150, X = s$X, Y = s$Y, Z = ar1(150),
            cond = if (i <= 2) "A" else "B")
  })
  do.call(rbind, units)
}
d2 <- make_two_pair_data()
pairs2 <- list(a = list(y = "Y", x = "X"), b = list(y = "Z", x = "X"))
r2 <- run_lts(d2, pairs2, cats = "cond", measured = TRUE)
cc <- ccf_table(r2)
summ <- r2$lts_ccf_summaries$lts_singleton_summ_metadata

test_that("singleton summaries have one row per unit x pair x lag range", {
  expect_equal(nrow(summ), 4 * 2 * 3)
  expect_equal(nrow(unique(summ[, c("id", "theFeature", "lag_range")])), nrow(summ))
  # pooled values (0.1.0) were identical across a unit's pairs
  z <- summ[summ$id == "c1" & summ$lag_range == "zeroLAG", ]
  expect_gt(abs(diff(z$mean_corr)), 1e-6)
})

test_that("singleton means equal the mean of that pair's CCF, not of all pairs", {
  for (u in unique(cc$id)) for (f in levels(droplevels(cc$theFeature))) {
    want <- mean(cc$theCCF[cc$id == u & cc$theFeature == f])
    got <- unique(summ$mean_corr[summ$id == u & summ$theFeature == f])
    expect_equal(got, want)
  }
})

test_that("lag at max is found per pair", {
  m <- r2$lts_ccf_summaries$lts_singleton_mut_modeMaxCorrLAG
  expect_equal(nrow(m), 8)
  yx <- m[grepl("^Y ", m$theFeature), ]
  expect_true(all(yx$LAGatMaxCCF == 3))
})

test_that("lts_summs_clean gives one row per unit with pair-specific columns", {
  s <- lts_summs_clean(r2)$lts_clean_summs
  expect_equal(nrow(s$lts_clean_summ_ccf), 4)
  expect_true("Y_vs_X_zeroLAG_mean_corr" %in% names(s$lts_clean_summ_ccf))
  expect_true("Z_vs_X_zeroLAG_mean_corr" %in% names(s$lts_clean_summ_ccf))
  u1 <- s$lts_clean_summ_ccf$id == "c1"
  expect_equal(s$lts_clean_summ_ccf$Y_vs_X_zeroLAG_mean_corr[u1],
               mean(cc$theCCF[cc$id == "c1" & grepl("^Y ", cc$theFeature)]))
  expect_equal(nrow(s$lts_clean_summ_join), 4)
})

test_that("with a single pair, lts_summs_clean keeps the 0.1.0 columns (minus 3 constant label columns)", {
  s <- lts_summs_clean(quiet(lts_in()))$lts_clean_summs
  dropped <- c("negativeLAG_lag_range", "positiveLAG_lag_range", "zeroLAG_lag_range") # held the labels themselves
  old_ccf <- readLines(test_path("fixtures", "summs_clean_ccf_names_0.1.0.txt"))
  old_join <- readLines(test_path("fixtures", "summs_clean_join_names_0.1.0.txt"))
  expect_equal(names(s$lts_clean_summ_ccf), setdiff(old_ccf, dropped))
  expect_equal(names(s$lts_clean_summ_join), setdiff(old_join, dropped))
  expect_equal(nrow(s$lts_clean_summ_ccf), 272)
})
