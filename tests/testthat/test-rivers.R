test_that("positive control: rain leads flow by ~1 day (Ash) and ~2 days (Thames)", {
  p <- quiet(ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                          groups = c("catchment", "season")))
  f <- ccf_features(p)
  med <- tapply(f$peak_lag, f$catchment, median)
  expect_equal(unname(med[["Ash at Mardock"]]), 1)
  expect_equal(unname(med[["Thames at Kingston"]]), 2)
  expect_true(all(tapply(f$asym, f$catchment, median) > 0))
})

test_that("rivers has the documented structure", {
  expect_equal(dim(rivers), c(24752L, 8L))
  expect_equal(length(unique(rivers$key)), 272L)
  expect_true(all(table(rivers$key) == 91))
  g <- ccf_grid(rivers, "key", "day")
  expect_true(all(g$status == "exact"))
})
