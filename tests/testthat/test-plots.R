# Plot functions return plot objects (they used to return integer(0), ignore
# plotType, or return a data frame).

pdf(NULL)
withr_close <- function() if (!is.null(grDevices::dev.list())) grDevices::dev.off()

two_level <- local({
  units <- lapply(1:6, function(i) {
    s <- shifted_pair(100, k = if (i <= 3) 2 else -2, seed = 600 + i)
    unit_df(paste0("u", i), t = 1:100, X = s$X, Y = s$Y,
            cond = if (i <= 3) "A" else "B", rep = if (i %% 2) "r1" else "r2")
  })
  run_lts(do.call(rbind, units), list(p = list(y = "Y", x = "X")))
})

test_that("lts_plot_ccfs honours plotType", {
  expect_s3_class(lts_plot_ccfs(two_level, plotType = "heatmapLagZero"), "ggplot")
  expect_s3_class(lts_plot_ccfs(two_level, plotType = "plt_dendr"), "ggplot")
  expect_s3_class(lts_plot_ccfs(two_level, plotType = "draw_treatmentDendrogram"), "ggplot")
  expect_s3_class(lts_plot_ccfs(two_level), "gtable")
})

test_that("lts_plot_ccfs with one level of category 1 returns the faceted plot", {
  one <- run_lts(unit_df("u1", t = 1:100, X = shifted_pair(100, 1, 1)$X, Y = shifted_pair(100, 1, 1)$Y),
                 list(p = list(y = "Y", x = "X")))
  expect_message(p <- lts_plot_ccfs(one), "no dendrogram")
  expect_s3_class(p, "ggplot")
  expect_error(lts_plot_ccfs(one, plotType = "plt_dendr"), "at least two levels")
})

test_that("lts_plot_ClustSum returns a Heatmap, including when removing a level", {
  expect_s4_class(lts_plot_ClustSum(two_level), "Heatmap")
  h <- lts_plot_ClustSum(two_level, .removeInstanceOfCategoricalByName = "^B$",
                         .categoryToRemoveInstanceFrom = "cond")
  expect_s4_class(h, "Heatmap")
  expect_equal(colnames(h@matrix), "A")
  expect_error(lts_plot_ClustSum(two_level, .removeInstanceOfCategoricalByName = "B",
                                 .categoryToRemoveInstanceFrom = "nope"), "must name one of")
})

test_that("lts_plot_coupled returns a ggplot", {
  expect_s3_class(lts_plot_coupled(two_level), "ggplot")
})

withr_close()
