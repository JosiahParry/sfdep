test_that("each location has a neighbor within the critical threshold", {
  geo <- sf::st_geometry(guerry)
  # spdep warns about subgraphs
  suppressMessages(suppressWarnings({
    nb <- st_dist_band(geo)
    nb_k3 <- st_dist_band(geo, upper = critical_threshold(geo, k = 3))
  }))

  expect_gte(min(st_cardinalties(nb)), 1)
  expect_gte(min(st_cardinalties(nb_k3)), 3)
})

test_that("critical_threshold() is the largest distance to a nearest neighbor", {
  points <- sf::st_sfc(lapply(c(0, 1, 5), function(x) sf::st_point(c(x, 0))))
  expect_equal(suppressWarnings(critical_threshold(points)), 4)
  expect_gte(suppressWarnings(critical_threshold(points)), 4)
})
