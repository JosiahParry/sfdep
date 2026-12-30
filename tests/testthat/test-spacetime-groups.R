test_that("group_by() accepts several variables", {
  skip_if_not_installed("dplyr")

  geo <- sf::st_sf(
    id = c("a", "b"),
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)))
  )
  df <- data.frame(id = c("a", "b"), time = 1:2, value = 1:2)
  x <- spacetime(df, geo, "id", "time")

  res <- dplyr::group_by(x, id, late = time > 1)
  expect_equal(dplyr::group_vars(res), c("id", "late"))
  expect_true(is_spacetime(res))

  res <- dplyr::group_by(dplyr::group_by(x, id), time, .add = TRUE)
  expect_equal(dplyr::group_vars(res), c("id", "time"))
})

test_that("ungroup() removes the groups of a spacetime object", {
  skip_if_not_installed("dplyr")

  geo <- sf::st_sf(
    id = c("a", "b"),
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)))
  )
  df <- data.frame(id = c("a", "b", "a", "b"), time = c(1, 1, 2, 2), value = 1:4)
  x <- spacetime(dplyr::as_tibble(df), geo, "id", "time")

  res <- dplyr::ungroup(dplyr::group_by(x, id, time))
  expect_equal(dplyr::group_vars(res), character())
  expect_s3_class(res, class(x), exact = TRUE)
  expect_equal(dplyr::mutate(res, value = mean(value))$value, rep(2.5, 4))

  # the spacetime attributes are kept
  spt_attrs <- c("active", "geometry", "loc_col", "time_col", "times", "n_locs")
  expect_equal(attributes(res)[spt_attrs], attributes(x)[spt_attrs])

  # a single group is removed
  res <- dplyr::ungroup(dplyr::group_by(x, id, time), time)
  expect_equal(dplyr::group_vars(res), "id")
  expect_true(is_spacetime(res))
})
