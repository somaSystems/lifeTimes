suppressMessages(library(lifeTimes))
set.seed(1); n <- 90; U <- 2000
res <- sapply(c(0, 0.5, 0.8, 0.95), function(phi) {
  d <- do.call(rbind, lapply(seq_len(U), function(u) {
    ar <- function() as.numeric(stats::filter(rnorm(n + 100), phi, method = "recursive"))[-(1:100)]
    data.frame(u = u, t = seq_len(n), x = ar(), y = ar())
  }))
  f <- function(pw) { p <- suppressWarnings(suppressMessages(ccf_profiles(d, y ~ x, unit = "u", time = "t", lag_max = 5, prewhiten = pw)))
    r <- p$r[p$lag == 0]; nn <- p$n[p$lag == 0]; mean(abs(r) > 1.96 / sqrt(nn)) }
  c(phi = phi, plain = f(FALSE), prewhitened = f(TRUE))
})
print(round(t(res), 3))
