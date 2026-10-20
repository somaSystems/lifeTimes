# CCFs that are NA (e.g. one series is constant) are removed with a message.
# Before 0.1.1 this branch called unqualified filter(), which resolved to
# stats::filter() unless dplyr was attached, and failed.

s <- shifted_pair(n = 120, k = 2, seed = 31)
d <- rbind(unit_df("ok", t = 1:120, X = s$X, Y = s$Y),
           unit_df("flat", t = 1:120, X = s$X, Y = rep(1, 120), rep = "r2"))
pair <- list(p = list(y = "Y", x = "X"))

test_that("a unit with an all-NA CCF is dropped with a message, without dplyr attached", {
  skip_if("package:dplyr" %in% search(), "dplyr is attached, so the 0.1.0 bug would be masked")
  inp <- lts_input(.tsData = d, .time = "time", .compare_categorical = c("cond", "rep"),
                   .pairedComparisons = pair, .uniqueID_colname = "id", .lagMax = 10)
  cc <- quiet(lts_ccf_df(lts_wide_ts_to_ccf(lts_tsToWide(inp), inp), inp))
  expect_message(j <- lts_metaData_ccf_join(cc, inp), "NA.*flat")
  expect_false(anyNA(j$theCCF))
  expect_equal(unique(j$id), "ok")
})

test_that("the full pipeline runs and keeps the other units", {
  r <- run_lts(d, pair)
  expect_equal(unique(ccf_table(r)$id), "ok")
  expect_equal(peak_lag(r, "ok"), 2)
})

test_that("scattered missing values use pairwise deletion, as stats::ccf(na.pass)", {
  y <- s$Y; y[c(5, 40, 41, 90)] <- NA
  dm <- unit_df("u1", t = 1:120, X = s$X, Y = y)
  cc <- ccf_table(run_lts(dm, pair))
  ref <- stats::ccf(y, s$X, lag.max = 10, plot = FALSE, na.action = stats::na.pass)
  expect_equal(cc$theCCF, as.numeric(ref$acf))
})
