# Synthetic data helpers for lifeTimes tests.
# Convention used throughout: shifted_pair(k) returns X and Y with Y[t] = X[t - k],
# i.e. X LEADS Y by k samples. With the pair (y = "Y", x = "X") the CCF peaks at +k.

ar1 <- function(n, phi = 0.6) as.numeric(stats::arima.sim(list(ar = phi), n = n))

shifted_pair <- function(n, k, seed) {
  set.seed(seed)
  pad <- abs(k) + 5
  z <- ar1(n + 2 * pad)
  idx <- (pad + 1):(pad + n)
  list(X = z[idx], Y = z[idx - k])
}

unit_df <- function(id, t, ..., cond = "A", rep = "r1") {
  data.frame(id = id, cond = cond, rep = rep, time = t, ..., stringsAsFactors = FALSE)
}

# lts_in() is chatty; keep test output clean
quiet <- function(expr) {
  out <- NULL
  utils::capture.output(suppressMessages(out <- expr))
  out
}

run_lts <- function(df, pairs, lag_max = 10, cats = c("cond", "rep"), measured = FALSE) {
  quiet(lts_in(.in_tsData = df, .in_time = "time",
               .in_compare_categorical = cats,
               .in_plot_measured_variables = measured,
               .in_pairedComparisons = pairs,
               .in_uniqueID_colname = "id",
               .in_lagMax = lag_max))
}

ccf_table <- function(res) res$lts_ccfs_with_meta$lts_metadf

peak_lag <- function(res, unit, feature = NULL) {
  cc <- ccf_table(res)
  cc <- cc[cc$id == unit, ]
  if (!is.null(feature)) cc <- cc[grepl(paste0("^", feature, " "), cc$theFeature), ]
  cc$theLAG[which.max(cc$theCCF)]
}
