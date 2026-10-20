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
  expect_message(w <- lts_tsToWide(inp), "Inserted 1 missing time point")
  expect_equal(w$time, 1:150)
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
