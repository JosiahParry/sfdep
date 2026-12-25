test_that("nb_union() drops the no-neighbor 0 when there are neighbors", {
  x <- structure(list(0L, 3L, 0L), class = "nb")
  y <- structure(list(2L, 1L, 0L), class = "nb")

  res <- nb_union(x, y)

  expect_equal(res[[1]], 2L)
  expect_equal(res[[2]], c(1L, 3L))
  expect_equal(res[[3]], 0L)
})
