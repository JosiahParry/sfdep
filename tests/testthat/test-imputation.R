# a row of four cells
cells <- sf::st_make_grid(
  sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 4, ymax = 1))),
  n = c(4, 1)
)
nb <- st_contiguity(cells)

test_that("impute_space() is the weighted mean of the known neighbors", {
  wt <- st_weights(nb)
  expect_equal(impute_space(c(1, NA, 5, 7), nb, wt), c(1, 3, 5, 7))
  # the missing neighbor is ignored
  expect_equal(impute_space(c(1, NA, NA, 7), nb, wt), c(1, 1, 7, 7))
  # there is no known neighbor
  expect_equal(impute_space(c(NA, NA, 5, 7), nb, wt), c(NA, 5, 5, 7))
  # known values do not change
  expect_equal(impute_space(1:4, nb, wt), 1:4)

  # weights that are not row standardized
  wt[[2]] <- c(3, 1)
  expect_equal(impute_space(c(1, NA, 5, 7), nb, wt)[2], (3 * 1 + 5) / 4)
})

test_that("impute_space() works without neighbors", {
  points <- sf::st_sfc(lapply(c(0, 1, 100), function(x) sf::st_point(c(x, 0))))
  nb <- suppressWarnings(st_dist_band(points, upper = 2))
  wt <- st_weights(nb, allow_zero = TRUE)
  expect_equal(impute_space(c(NA, 4, NA), nb, wt), c(4, 4, NA))
})

test_that("impute_time() uses the time between observations", {
  skip_if_not_installed("zoo")

  expect_equal(impute_time(c(1, NA, 3)), c(1, 2, 3))
  expect_equal(impute_time(c(0, NA, 10), c(2010, 2011, 2020)), c(0, 1, 10))
  dates <- as.Date(c("2020-01-01", "2020-01-02", "2020-01-05"))
  expect_equal(impute_time(c(0, NA, 4), dates), c(0, 1, 4))

  # the order of the rows does not matter
  expect_equal(impute_time(c(10, 0, NA), c(2020, 2010, 2011)), c(10, 0, 1))
  expect_equal(impute_time(c(NA, 1, 5), c(3, 1, 4), "locf"), c(1, 1, 5))
})

test_that("impute_time() does not extrapolate", {
  skip_if_not_installed("zoo")

  x <- c(NA, 1, NA, 9, NA)
  expect_equal(impute_time(x), c(NA, 1, 5, 9, NA))
  expect_equal(which(is.na(impute_time(x, method = "spline"))), c(1, 5))
  expect_equal(impute_time(x, method = "locf"), c(NA, 1, 1, 9, 9))
  expect_equal(impute_time(x, method = "nocb"), c(1, 1, 9, 9, NA))
})

test_that("impute_time() leaves long gaps and short series", {
  skip_if_not_installed("zoo")

  x <- c(1, NA, 3, NA, NA, 9)
  expect_equal(impute_time(x, max_gap = 1), c(1, 2, 3, NA, NA, 9))
  expect_equal(impute_time(c(NA, 1, NA)), c(NA, 1, NA))
  expect_equal(impute_time(c(NA_real_, NA_real_)), c(NA_real_, NA_real_))
})

test_that("the imputation functions check their input", {
  skip_if_not_installed("zoo")

  expect_error(impute_space(letters[1:4], nb), "numeric")
  expect_error(impute_space(c(1, NA), nb), "2 values")
  expect_error(impute_time(c(1, NA), c(1, 1)), "unique")
  expect_error(impute_time(c(1, NA), 1:3), "same length")
  expect_error(impute_time(c(1, NA), method = "mean"), "method")
})

test_that("compare_imputation() imputes the removed values", {
  skip_if_not_installed("zoo")

  geo <- sf::st_sf(id = c("d", "b", "a", "c"), geometry = cells)
  df <- expand.grid(time = 1:6, id = geo$id, stringsAsFactors = FALSE)
  # linear in time, which can be interpolated without an error
  df$value <- match(df$id, geo$id)^2 + 10 * df$time
  # the rows of the data are not in the order of the geometry
  set.seed(1)
  x <- spacetime(df[sample(nrow(df)), ], geo, "id", "time")

  res <- compare_imputation(x, "value", prop = 0.25)
  expect_named(res, c("location", "period", "observed", "space", "time"))
  expect_equal(nrow(res), 6)
  expect_equal(res$observed, match(res$location, geo$id)^2 + 10 * res$period)

  inner <- !is.na(res$time)
  expect_true(all(res$period[!inner] %in% c(1, 6)))
  expect_equal(res$time[inner], res$observed[inner])

  # one removed value: the mean of the neighbors
  res <- compare_imputation(x, "value", prop = 0.01)
  position <- match(res$location, geo$id)
  expect_equal(res$space, mean(nb[[position]]^2) + 10 * res$period)
})

test_that("compare_imputation() uses the provided neighbors", {
  skip_if_not_installed("zoo")

  geo <- sf::st_sf(id = 1:4, geometry = cells)
  # every cell is a neighbor of all other cells
  geo$nb <- structure(lapply(1:4, function(i) (1:4)[-i]), class = "nb")
  geo$wt <- st_weights(geo$nb)
  df <- expand.grid(id = 1:4, time = 1:3)
  df$value <- df$id
  x <- spacetime(df, geo, "id", "time")

  res <- compare_imputation(x, "value", 0.01, nb_col = "nb", wt_col = "wt")
  expect_equal(res$space, (10 - res$location) / 3)
  expect_error(compare_imputation(x, "value", nb_col = "nb"), "wt_col")
  expect_error(compare_imputation(x, "z"), "Can't find column")
  expect_error(compare_imputation(x, "value", prop = 2), "between 0 and 1")
  expect_error(
    suppressMessages(compare_imputation(x[-1, ], "value")),
    "spacetime cube"
  )
})
