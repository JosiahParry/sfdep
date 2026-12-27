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
