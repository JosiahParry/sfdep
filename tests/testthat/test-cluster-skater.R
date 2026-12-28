nb <- st_contiguity(guerry)
x <- sf::st_drop_geometry(guerry)[c("crime_pers", "literacy", "suicides")]

test_that("cluster_skater() finds known clusters", {
  # a row of six cells, the values change between the third and fourth cell
  cells <- sf::st_make_grid(
    sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 6, ymax = 1))),
    n = c(6, 1)
  )
  row_nb <- st_contiguity(cells)

  res <- cluster_skater(c(1, 1.1, 1.2, 9, 9.1, 9.2), row_nb, k = 2)
  expect_type(res, "integer")
  expect_equal(length(unique(res[1:3])), 1)
  expect_equal(length(unique(res[4:6])), 1)
  expect_false(res[1] == res[4])

  # equal values that are not connected are not put in the same cluster
  res <- cluster_skater(c(1, 1.1, 9, 9.1, 1, 1.1), row_nb, k = 3)
  expect_equal(match(res, unique(res)), c(1, 1, 2, 2, 3, 3))
})

test_that("cluster_skater() returns the clusters of spdep::skater()", {
  m <- scale(x)
  tree <- spdep::mstree(
    spdep::nb2listw(nb, spdep::nbcosts(nb, m), style = "B"),
    ini = 1
  )
  expected <- spdep::skater(tree[, 1:2], m, ncuts = 4)$groups

  expect_equal(cluster_skater(x, nb, k = 5), expected)
  expect_equal(cluster_skater(as.list(x), nb, k = 5), expected)
  expect_equal(cluster_skater(x, include_self(nb), k = 5), expected)
})

test_that("cluster_skater() returns connected clusters", {
  res <- cluster_skater(x, nb, k = 6)
  expect_setequal(res, 1:6)
  for (i in 1:6) {
    # spdep warns when a cluster has a single observation without neighbors
    sub_nb <- suppressWarnings(spdep::subset.nb(nb, res == i))
    expect_equal(spdep::n.comp.nb(sub_nb)$nc, 1)
  }
  expect_equal(cluster_skater(x, nb, k = 1), rep(1L, nrow(guerry)))
})

test_that("cluster_skater() respects the minimum size", {
  res <- cluster_skater(x, nb, k = 4, min_size = 10)
  expect_gte(min(table(res)), 10)

  res <- cluster_skater(x, nb, k = 4, min_size = 3000, size = guerry$pop1831)
  expect_gte(min(tapply(guerry$pop1831, res, sum)), 3000)

  expect_warning(
    cluster_skater(x, nb, k = 10, min_size = 30),
    "of 10 clusters"
  )
})

test_that("cluster_skater() checks its input", {
  expect_error(cluster_skater(x[1:10, ], nb, 3), "10 observations")
  expect_error(cluster_skater(c(NA, x$literacy[-1]), nb, 3), "missing values")
  expect_error(cluster_skater(rep(1, 85), nb, 3), "constant")
  expect_error(cluster_skater(x, nb, 0), "whole number")
  expect_error(cluster_skater(x, nb, 2.5), "whole number")

  apart <- sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(0, 1)))
  apart <- st_knn(c(apart, apart + c(100, 100)), k = 1)
  expect_error(cluster_skater(1:4, apart, 2), "2 disconnected groups")
})
