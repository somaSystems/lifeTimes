test_that("lts_pairsMaker returns all non-redundant, non-self pairs as (y, x)", {
  p <- lts_pairsMaker(c("a", "b", "c"))
  expect_length(p, 3)
  expect_true(all(vapply(p, function(e) identical(names(e), c("y", "x")), logical(1))))
  got <- vapply(p, function(e) paste(e$y, e$x), character(1), USE.NAMES = FALSE)
  expect_setequal(got, c("a b", "a c", "b c"))
})

test_that("lts_pairsMaker(defined = TRUE) keeps the given order: first column = y", {
  m <- rbind(c("Polarity_cell", "Polarity_nucleus"), c("Volume_cell", "Volume_nucleus"))
  p <- lts_pairsMaker(m, defined = TRUE)
  expect_length(p, 2)
  expect_equal(unname(p[[1]]), list("Polarity_cell", "Polarity_nucleus"))
  expect_equal(p[[1]], list(y = "Polarity_cell", x = "Polarity_nucleus"))
  expect_equal(p[[2]], list(y = "Volume_cell", x = "Volume_nucleus"))
})
