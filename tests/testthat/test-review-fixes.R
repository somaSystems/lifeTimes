# Cases raised by the independent review of the 0.1.1 series.

s <- shifted_pair(n = 100, k = 3, seed = 900)
z <- ar1(100)
d2p <- rbind(unit_df("u1", t = 1:100, X = s$X, Y = s$Y, Z = z),
             unit_df("u2", t = 1:100, X = s$X, Y = s$Y, Z = z, cond = "B"))
two_pairs <- list(a = list(y = "Y", x = "X"), b = list(y = "Z", x = "X"))

test_that("per-lag summaries are per pair", {
  r <- run_lts(d2p, two_pairs, cats = "cond", measured = TRUE)
  pl <- as.data.frame(r$lts_ccf_summaries$lts_summ_perLAG)
  cc <- ccf_table(r)
  yx3 <- pl$mean_corr[grepl("^Y ", pl$theFeature) & pl$theLAG == 3]
  expect_equal(yx3, mean(cc$theCCF[grepl("^Y ", cc$theFeature) & cc$theLAG == 3]))
  expect_equal(nrow(pl), 2 * 21)
})

test_that("metadata that varies within a unit is rejected (it duplicated CCF rows)", {
  d <- transform(d2p, meta = time %% 2)
  expect_error(quiet(lts_in(.in_tsData = d, .in_time = "time", .in_compare_categorical = "cond",
                            .in_plot_measured_variables = TRUE, .in_pairedComparisons = two_pairs,
                            .in_uniqueID_colname = "id", .in_lagMax = 10, .in_metaData = "meta")),
               "constant within each unit")
  ok <- transform(d2p, meta = ifelse(id == "u1", "m1", "m2"))
  r <- quiet(lts_in(.in_tsData = ok, .in_time = "time", .in_compare_categorical = "cond",
                    .in_plot_measured_variables = TRUE, .in_pairedComparisons = two_pairs,
                    .in_uniqueID_colname = "id", .in_lagMax = 10, .in_metaData = "meta"))
  expect_equal(nrow(ccf_table(r)), 2 * 2 * 21)
})

test_that("raw-series summaries in lts_summs_clean ignore missing values", {
  d <- d2p; d$Y[5] <- NA
  r <- run_lts(d, two_pairs, cats = "cond", measured = TRUE)
  o <- lts_summs_clean(r)$lts_clean_summs$lts_clean_summ_original
  expect_equal(o$Y_mean[o$id == "u1"], mean(d$Y[d$id == "u1"], na.rm = TRUE))
  expect_false(anyNA(o$Y_IQR))
})

test_that("lts_pairsMaker handles factor columns and honours y/x column names", {
  f <- data.frame(a = factor(c("Y", "Z")), b = factor(c("X", "X")))
  expect_equal(lts_pairsMaker(f, defined = TRUE)[[1]], list(y = "Y", x = "X"))
  nx <- data.frame(x = "X", y = "Y")
  expect_equal(lts_pairsMaker(nx, defined = TRUE)[[1]], list(y = "Y", x = "X"))
})

test_that("a single bare pair gets a helpful message", {
  expect_error(run_lts(d2p, list(y = "Y", x = "X")), "Wrap it in a list")
})

test_that("categorical variables that are not fully crossed give a clear error", {
  d <- rbind(unit_df("a1", t = 1:100, X = s$X, Y = s$Y, cond = "A", rep = "r1"),
             unit_df("b2", t = 1:100, X = s$X, Y = s$Y, cond = "B", rep = "r2"))
  expect_error(run_lts(d, list(p = list(y = "Y", x = "X"))), "fully crossed")
})
