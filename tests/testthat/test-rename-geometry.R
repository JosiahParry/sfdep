points <- sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = 4326)

test_that("st_rename_geometry() only changes the name", {
  x <- sf::st_sf(id = 1:2, geom = points, value = 3:4)
  res <- st_rename_geometry(x)

  expect_s3_class(res, "sf")
  expect_named(res, sub("geom", "geometry", names(x)))
  expect_equal(attr(res, "sf_column"), "geometry")
  expect_equal(sf::st_geometry(res), points)
  expect_equal(sf::st_drop_geometry(res), sf::st_drop_geometry(x))
  expect_equal(names(attr(res, "agr")), c("id", "value"))

  expect_equal(st_rename_geometry(res, "geom"), x)
  expect_identical(st_rename_geometry(x, "geom"), x)
})

test_that("st_rename_geometry() keeps other geometry columns", {
  x <- sf::st_sf(id = 1:2, geom = points)
  x$centroid <- points
  res <- st_rename_geometry(x)
  expect_setequal(names(res), c("id", "geometry", "centroid"))
  expect_equal(attr(res, "sf_column"), "geometry")
})

test_that("st_rename_geometry() works with tibbles", {
  skip_if_not_installed("tibble")

  x <- sf::st_as_sf(tibble::tibble(id = 1:2, geom = points))
  expect_s3_class(st_rename_geometry(x), class(x), exact = TRUE)
})

test_that("st_rename_geometry() checks its input", {
  x <- sf::st_sf(id = 1:2, geom = points)
  expect_error(st_rename_geometry(x, "id"), "already has a column")
  expect_error(st_rename_geometry(x, c("a", "b")), "single string")
  expect_error(st_rename_geometry(data.frame(id = 1)), "sf")
})
