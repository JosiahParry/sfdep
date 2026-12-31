test_that("is_spacetime_cube() returns TRUE for valid cubes", {
  skip_if_not_installed("zoo")

  geo <- data.frame(id = c("b", "a"), stringsAsFactors = FALSE)
  df <- data.frame(
    id = c("a", "a", "b", "b"),
    time = c(1L, 2L, 1L, 2L),
    stringsAsFactors = FALSE
  )

  x <- new_spacetime_data(df, geo, "id", "time")
  expect_true(is_spacetime_cube(x))
  expect_true(is_spacetime_cube(activate(x, "geometry")))
})

test_that("is_spacetime_cube() rejects mismatched or NA locations", {
  skip_if_not_installed("zoo")

  geo <- data.frame(id = c("a", "b"), stringsAsFactors = FALSE)

  df_mismatch <- data.frame(
    id = c("a", "a", "c", "c"),
    time = c(1L, 2L, 1L, 2L),
    stringsAsFactors = FALSE
  )
  expect_message(
    res_mismatch <- is_spacetime_cube(
      new_spacetime_data(df_mismatch, geo, "id", "time")
    ),
    "Locations in data do not match locations in geometry"
  )
  expect_false(res_mismatch)

  df_na_loc <- data.frame(
    id = c("a", "a", NA_character_, NA_character_),
    time = c(1L, 2L, 1L, 2L),
    stringsAsFactors = FALSE
  )
  expect_message(
    res_na_loc <- is_spacetime_cube(
      new_spacetime_data(df_na_loc, geo, "id", "time")
    ),
    "Locations in data do not match locations in geometry"
  )
  expect_false(res_na_loc)

  geo_na <- data.frame(id = c("a", NA_character_), stringsAsFactors = FALSE)
  df_valid <- data.frame(
    id = c("a", "a", "b", "b"),
    time = c(1L, 2L, 1L, 2L),
    stringsAsFactors = FALSE
  )
  expect_message(
    res_geo_na <- is_spacetime_cube(
      new_spacetime_data(df_valid, geo_na, "id", "time")
    ),
    "Locations in data do not match locations in geometry"
  )
  expect_false(res_geo_na)
})

test_that("is_spacetime_cube() rejects empty spacetime objects", {
  skip_if_not_installed("zoo")

  df_empty <- data.frame(
    id = character(0),
    time = integer(0),
    stringsAsFactors = FALSE
  )
  geo <- data.frame(id = c("a", "b"), stringsAsFactors = FALSE)
  geo_empty <- data.frame(id = character(0), stringsAsFactors = FALSE)

  expect_message(
    res_with_locs <- is_spacetime_cube(
      new_spacetime_data(df_empty, geo, "id", "time")
    ),
    "at least one location and one time period"
  )
  expect_false(res_with_locs)

  expect_message(
    res_no_locs <- is_spacetime_cube(
      new_spacetime_data(df_empty, geo_empty, "id", "time")
    ),
    "at least one location and one time period"
  )
  expect_false(res_no_locs)
})

test_that("is_spacetime_cube() preserves row, time, and duplicate checks", {
  skip_if_not_installed("zoo")

  geo <- data.frame(id = c("a", "b"), stringsAsFactors = FALSE)

  df_na_time <- data.frame(
    id = c("a", "a", "b", "b"),
    time = c(1L, 2L, 1L, NA_integer_),
    stringsAsFactors = FALSE
  )
  expect_message(
    res_na_time <- is_spacetime_cube(
      new_spacetime_data(df_na_time, geo, "id", "time")
    ),
    "Not every time period has an observation"
  )
  expect_false(res_na_time)

  df_incomplete <- data.frame(
    id = c("a", "a", "b"),
    time = c(1L, 2L, 1L),
    stringsAsFactors = FALSE
  )
  expect_message(
    res_incomplete <- is_spacetime_cube(
      new_spacetime_data(df_incomplete, geo, "id", "time")
    ),
    "Number of rows does not equal"
  )
  expect_false(res_incomplete)

  df_disjoint <- data.frame(
    id = c("a", "a", "b", "b"),
    time = c(1L, 1L, 2L, 2L),
    stringsAsFactors = FALSE
  )
  expect_message(
    res_disjoint <- is_spacetime_cube(
      new_spacetime_data(df_disjoint, geo, "id", "time")
    ),
    "exactly 1 value"
  )
  expect_false(res_disjoint)
})
