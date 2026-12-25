test_that("complete_spacetime_cube() keeps grouping of grouped data", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("zoo")

  geo <- sf::st_sf(
    id = c("a", "b"),
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)))
  )
  df <- data.frame(id = c("a", "a", "b"), time = c(1L, 2L, 1L), value = 1:3)
  x <- dplyr::group_by(spacetime(df, geo, "id", "time"), id)

  res <- suppressMessages(complete_spacetime_cube(x))

  expect_s3_class(res, c("spacetime", "grouped_df"))
  expect_equal(dplyr::group_vars(res), "id")
  expect_equal(dplyr::group_size(res), c(2L, 2L))
})
