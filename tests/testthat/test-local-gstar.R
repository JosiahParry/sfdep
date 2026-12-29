test_that("local_gstar and local_gstar_perm error when self.included is missing or FALSE", {
  x <- guerry$crime_pers
  nb_no_focal <- st_contiguity(guerry)
  wt <- st_weights(nb_no_focal)

  nb_false <- nb_no_focal
  attr(nb_false, "self.included") <- FALSE

  for (nb in list(nb_no_focal, nb_false)) {
    expect_error(local_gstar(x, nb, wt), regexp = "self\\.included")
    expect_error(local_gstar(x, nb, wt), regexp = "include_self\\(nb\\)")
    expect_error(
      local_gstar_perm(x, nb, wt, nsim = 19),
      regexp = "self\\.included"
    )
    expect_error(
      local_gstar_perm(x, nb, wt, nsim = 19),
      regexp = "include_self\\(nb\\)"
    )
  }
})

test_that("local_gstar and local_gstar_perm preserve non-default weights when self is included", {
  x <- guerry$crime_pers
  nb <- include_self(st_contiguity(guerry))
  wt <- lapply(nb, function(idx) {
    w <- seq_along(idx)
    w / sum(w)
  })
  attr(wt, "W") <- TRUE

  res <- expect_silent(local_gstar(x, nb, wt))
  expected <- unclass(spdep::localG(x, recreate_listw(nb, wt)))
  expect_equal(as.numeric(res), as.numeric(expected))

  default_res <- local_gstar(x, nb, st_weights(nb))
  expect_gt(max(abs(as.numeric(res) - as.numeric(default_res))), 0.1)

  set.seed(19870630)
  res_perm <- expect_silent(local_gstar_perm(x, nb, wt, nsim = 19))

  set.seed(19870630)
  expected_perm <- spdep::localG_perm(x, recreate_listw(nb, wt), nsim = 19)
  expected_internals <- attr(expected_perm, "internals")

  expect_s3_class(res_perm, "data.frame")
  expect_equal(nrow(res_perm), length(x))
  expect_equal(names(res_perm)[1], "gi_star")
  expect_equal(res_perm$gi_star, as.numeric(expected_perm))
  expect_equal(res_perm$e_gi, as.numeric(expected_internals[, 2]))
  expect_equal(res_perm$var_gi, as.numeric(expected_internals[, 3]))
})

test_that("local_gstar and local_gstar_perm accept neighbors copied by set_nbs()", {
  # the copied columns have no `self.included` attribute
  df <- read.csv(
    system.file("extdata", "bos-ecometric.csv", package = "sfdep"),
    colClasses = c("character", "character", "integer", "double", "Date")
  )
  geo <- sf::st_read(
    system.file("extdata", "bos-ecometric.geojson", package = "sfdep"),
    quiet = TRUE
  )
  bos <- activate(
    spacetime(df, geo, .loc_col = ".region_id", .time_col = "time_period"),
    "geometry"
  )
  bos$nb <- include_self(st_contiguity(bos))
  bos$wt <- st_weights(bos$nb)
  expected_nb <- bos$nb

  cube <- set_wts(set_nbs(bos))
  slice <- cube[cube$time_period == min(cube$time_period), ]
  expected <- spdep::localG(
    slice$value,
    recreate_listw(expected_nb, st_weights(expected_nb))
  )

  expect_equal(
    as.numeric(local_gstar(slice$value, slice$nb, slice$wt)),
    as.numeric(expected)
  )
  expect_equal(
    local_gstar_perm(slice$value, slice$nb, slice$wt, nsim = 19)$gi_star,
    as.numeric(expected)
  )

  bos$nb <- st_contiguity(bos)
  cube <- set_nbs(bos)
  slice <- cube[cube$time_period == min(cube$time_period), ]
  expect_error(local_gstar(slice$value, slice$nb, slice$wt), "include_self")
})
