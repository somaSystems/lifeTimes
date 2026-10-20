# Each unit's CCF must be computed on that unit's series in time order,
# whatever the order of input rows and whenever each unit starts or stops.

sorted_ccf <- function(res) {
  cc <- ccf_table(res)
  cc <- cc[order(cc$id, as.character(cc$theFeature), cc$theLAG), c("id", "theFeature", "theLAG", "theCCF")]
  rownames(cc) <- NULL
  cc
}

ref_ccf <- function(y, x, lag_max = 10) {
  as.numeric(stats::ccf(y, x, lag.max = lag_max, plot = FALSE, na.action = stats::na.pass)$acf)
}

sa <- shifted_pair(n = 100, k = 3, seed = 11)
sb <- shifted_pair(n = 150, k = 3, seed = 12)
staggered <- rbind(
  unit_df("A", t = 51:150, X = sa$X, Y = sa$Y),            # starts late
  unit_df("B", t = 1:150, X = sb$X, Y = sb$Y, rep = "r2")  # listed second
)
pair <- list(p = list(y = "Y", x = "X"))

test_that("staggered starts: each unit's CCF equals stats::ccf on its own sorted series", {
  cc <- ccf_table(run_lts(staggered, pair))
  expect_equal(cc$theCCF[cc$id == "A"], ref_ccf(sa$Y, sa$X))
  expect_equal(cc$theCCF[cc$id == "B"], ref_ccf(sb$Y, sb$X))
})

test_that("results do not depend on the order of input rows", {
  set.seed(3)
  shuffled <- staggered[sample(nrow(staggered)), ]
  expect_equal(sorted_ccf(run_lts(shuffled, pair)), sorted_ccf(run_lts(staggered, pair)))
})

test_that("time points missing from every unit are filled with NA, so lags stay in time steps", {
  gappy <- staggered[staggered$time != 80, ]
  inp <- lts_input(.tsData = gappy, .time = "time", .compare_categorical = c("cond", "rep"),
                   .pairedComparisons = pair, .uniqueID_colname = "id", .lagMax = 10)
  expect_message(lts_wide_ts_to_ccf(.lts_variables = inp), "Inserted 2 missing time point.*in 2 unit")
  cc <- ccf_table(run_lts(gappy, pair))
  yb <- sb$Y; xb <- sb$X; yb[80] <- NA; xb[80] <- NA
  expect_equal(cc$theCCF[cc$id == "B"], ref_ccf(yb, xb))
})

test_that("irregular sampling gives a warning", {
  d <- unit_df("u1", t = c(1, 2, 3.3, 4, 5, 6, 7, 8, 9, 10, 11, 12), X = rnorm(12), Y = rnorm(12))
  expect_warning(run_lts(d, pair, lag_max = 3), "not evenly spaced")
})

test_that("variable names that are prefixes of each other are not confused", {
  s <- shifted_pair(n = 120, k = 2, seed = 13)
  set.seed(14)
  d <- unit_df("u1", t = 1:120, speed = s$Y, area = s$X, area_nuc = ar1(120))
  r <- run_lts(d, list(a = list(y = "speed", x = "area"), b = list(y = "area_nuc", x = "speed")),
               cats = "cond", measured = TRUE)
  cc <- ccf_table(r)
  expect_equal(cc$theCCF[grepl("^speed ", cc$theFeature)], ref_ccf(d$speed, d$area))
  expect_equal(cc$theCCF[grepl("^area_nuc ", cc$theFeature)], ref_ccf(d$area_nuc, d$speed))
})

test_that("unit IDs containing regex characters are matched literally", {
  s1 <- shifted_pair(n = 120, k = 3, seed = 15)
  s2 <- shifted_pair(n = 120, k = -5, seed = 16)
  d <- rbind(unit_df("1.5", t = 1:120, X = s1$X, Y = s1$Y),
             unit_df("125", t = 1:120, X = s2$X, Y = s2$Y, rep = "r2"))
  r <- run_lts(d, pair)
  expect_equal(peak_lag(r, "1.5"), 3)
  expect_equal(peak_lag(r, "125"), -5)
})

# --- units are aligned on their own time grids (review of 0.1.1 draft) -------

four_units <- function(times_fun, lags = c(3, 3, -2, -2), n = 120) {
  do.call(rbind, lapply(seq_along(lags), function(i) {
    s <- shifted_pair(n, lags[i], seed = 700 + i)
    unit_df(paste0("p", i), t = times_fun(i, n), X = s$X, Y = s$Y,
            cond = if (i <= 2) "A" else "B", rep = if (i %% 2) "r1" else "r2")
  }))
}
peaks <- function(r) vapply(paste0("p", 1:4), function(u) peak_lag(r, u), numeric(1), USE.NAMES = FALSE)

test_that("stage positions acquired seconds apart do not interfere", {
  d <- four_units(function(i, n) 300 * (0:(n - 1)) + 12 * (i - 1)) # frames every 300 s, offsets 0/12/24/36 s
  expect_equal(peaks(run_lts(d, pair)), c(3, 3, -2, -2))
})

test_that("acquisition jitter is treated as regular sampling, with a message", {
  set.seed(5)
  d <- four_units(function(i, n) round(300 * (0:(n - 1)) + stats::runif(n, -2, 2), 1))
  inp <- lts_input(.tsData = d, .time = "time", .compare_categorical = c("cond", "rep"),
                   .pairedComparisons = pair, .uniqueID_colname = "id", .lagMax = 10)
  expect_message(lts_wide_ts_to_ccf(.lts_variables = inp), "treated as regularly sampled")
  expect_equal(peaks(run_lts(d, pair)), c(3, 3, -2, -2))
})

test_that("epoch-scale times with frames missing from every unit are completed", {
  base <- 1.6e9
  d <- four_units(function(i, n) base + 0.1 * (0:(n - 1)))
  d <- d[!(round((d$time - base) / 0.1) %in% c(30, 31, 60)), ]
  r <- run_lts(d, pair)
  expect_equal(peaks(r), c(3, 3, -2, -2))
  s <- shifted_pair(120, 3, seed = 701); y <- s$Y; x <- s$X; y[c(31, 32, 61)] <- NA; x[c(31, 32, 61)] <- NA
  expect_equal(ccf_table(r)$theCCF[ccf_table(r)$id == "p1"], ref_ccf(y, x))
})

test_that("time values built in different ways (0.1 * k vs k / 10) are not misaligned", {
  d <- four_units(function(i, n) if (i %% 2) 0.1 * (0:(n - 1)) else (0:(n - 1)) / 10)
  expect_equal(peaks(run_lts(d, pair)), c(3, 3, -2, -2))
})

test_that("Date and POSIXct time columns are accepted", {
  d <- four_units(function(i, n) as.Date("2020-01-01") + 0:(n - 1))
  expect_equal(peaks(run_lts(d, pair)), c(3, 3, -2, -2))
  d$time <- as.POSIXct("2020-01-01", tz = "UTC") + 60 * (0:119)
  expect_equal(peaks(run_lts(d, pair)), c(3, 3, -2, -2))
})

test_that("default lag.max is shared: the stats::ccf default for the longest unit", {
  cc <- ccf_table(run_lts(staggered, pair, lag_max = NULL)) # units of 100 and 150 points
  expect_equal(range(cc$theLAG[cc$id == "A"]), c(-18, 18))
  expect_equal(range(cc$theLAG[cc$id == "B"]), c(-18, 18))
  expect_equal(cc$theCCF[cc$id == "B"], ref_ccf(sb$Y, sb$X, lag_max = 18))
})

test_that("units sampled at different steps give a warning", {
  d <- four_units(function(i, n) if (i == 1) 2 * (0:(n - 1)) else 0:(n - 1))
  expect_warning(run_lts(d, pair), "different time steps")
})
