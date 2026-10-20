# Input that used to fail cryptically, or be mis-handled silently, must now
# stop with an informative error before anything is computed.

s <- shifted_pair(n = 60, k = 2, seed = 2)
ok <- unit_df("u1", t = 1:60, X = s$X, Y = s$Y)
pair <- list(p = list(y = "Y", x = "X"))

test_that("well-formed input passes and the default dataset runs", {
  expect_silent(lts_input(.tsData = ok, .time = "time", .compare_categorical = c("cond", "rep"),
                          .pairedComparisons = pair, .uniqueID_colname = "id"))
  expect_true(is.list(quiet(lts_in())))
})

test_that("unit IDs reused across categories are rejected", {
  d <- rbind(ok, transform(ok, cond = "B"))
  expect_error(run_lts(d, pair), "more than one combination")
})

test_that("two rows for one unit at one time point are rejected", {
  d <- rbind(ok, ok[1, ])
  expect_error(run_lts(d, pair), "more than one row at the same time point")
})

test_that("missing columns are named", {
  expect_error(run_lts(ok, list(p = list(y = "Y", x = "Z"))), "not found.*Z")
})

test_that("time must be numeric (or a date-time) and complete", {
  expect_error(run_lts(transform(ok, time = as.character(time)), pair), "must be numeric")
  d <- ok; d$time[3] <- NA
  expect_error(run_lts(d, pair), "contains NA")
})

test_that("measured variables must be numeric", {
  expect_error(run_lts(transform(ok, X = as.character(X)), pair), "must be numeric: X")
})

test_that("'/' in IDs or category values is allowed", {
  expect_equal(peak_lag(run_lts(transform(ok, id = "a/b"), pair), "a/b"), 2)
  expect_equal(peak_lag(run_lts(transform(ok, cond = "DMSO/EGF"), pair), "u1"), 2)
})

test_that("non-finite times are rejected; logical measured variables are accepted", {
  d <- ok; d$time[60] <- Inf
  expect_error(run_lts(d, pair), "non-finite")
  expect_true(is.list(run_lts(transform(ok, L = X > 0), list(p = list(y = "Y", x = "L")))))
})

test_that("number of categorical variables must match the plotting design", {
  expect_error(run_lts(ok, pair, cats = "cond"), "exactly two categorical")
  expect_error(run_lts(transform(ok, batch = "b"), pair, cats = c("cond", "rep", "batch")),
               "exactly two categorical")
  expect_error(run_lts(ok, pair, cats = c("cond", "rep"), measured = TRUE), "exactly one categorical")
})

test_that("two categorical variables with several pairs is rejected rather than pooled", {
  d <- transform(ok, Z = X)
  expect_error(run_lts(d, list(a = list(y = "Y", x = "X"), b = list(y = "Z", x = "X"))),
               "only one variable pair")
})

test_that("malformed pairs are rejected", {
  expect_error(run_lts(ok, list(p = list(a = "Y", b = "X"))), "named exactly")
  expect_error(run_lts(ok, list(p = list("Y"))), "exactly two column names")
  expect_error(run_lts(ok, list(p = list("Y", "Y"))), "with itself")
})
