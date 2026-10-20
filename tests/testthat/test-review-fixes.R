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

test_that("mode-lag keys keep NA and the string 'NA' apart", {
  mk <- function(id, rep, k, seed) { s <- shifted_pair(100, k, seed); unit_df(id, t = 1:100, X = s$X, Y = s$Y, rep = rep) }
  d <- rbind(mk("a", "NA", 2, 1), mk("b", "NA", 2, 2), mk("c", NA, 6, 3), mk("e", NA, 6, 4))
  g <- lts_mode_lags(
    data.frame(rep = c("NA", "NA", NA, NA), LAGatMaxCCF = c(2, 2, 6, 6)),
    data.frame(rep = c("NA", NA), theLAG = c(2, 6), theCCF = c(1, 1)),
    "rep", c("mode", "ties"))
  expect_equal(g$mode[!is.na(g$rep)], 2)
  expect_equal(g$mode[is.na(g$rep)], 6)
})

test_that("a unit with no observed values gets NA raw summaries, not Inf or 0", {
  d <- rbind(d2p, transform(d2p[d2p$id == "u2", ], id = "u3"))
  d$Y[d$id == "u2"] <- NA
  r <- suppressWarnings(run_lts(d, two_pairs, cats = "cond", measured = TRUE))
  o <- lts_summs_clean(r)$lts_clean_summs$lts_clean_summ_original
  expect_true(all(is.na(unlist(o[o$id == "u2", grep("^Y_", names(o))]))))
})

test_that(".metaData naming a categorical column, and empty-string categories, are rejected", {
  expect_error(quiet(lts_in(.in_tsData = d2p, .in_time = "time", .in_compare_categorical = "cond",
                            .in_plot_measured_variables = TRUE, .in_pairedComparisons = two_pairs,
                            .in_uniqueID_colname = "id", .in_metaData = "cond")), "must not include")
  expect_error(run_lts(transform(d2p, cond = ""), two_pairs, cats = "cond", measured = TRUE), "empty-string")
})
