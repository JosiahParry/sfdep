test_that("emerging_hotspot_analysis() labels results with their location", {
  skip_if_not_installed("Kendall")
  skip_if_not_installed("zoo")

  ids <- rev(letters[1:8])
  geo <- sf::st_sf(
    id = ids,
    geometry = sf::st_sfc(
      lapply(seq_along(ids), function(i) sf::st_point(c(i, 0)))
    )
  )
  df <- expand.grid(id = ids, time = 1:6, stringsAsFactors = FALSE)
  df$value <- match(df$id, ids)^2 + (df$time * match(df$id, ids)) %% 7

  res <- suppressWarnings(emerging_hotspot_analysis(
    spacetime(df, geo, "id", "time"), "value", nsim = 9, include_gi = TRUE
  ))

  # `df` is already sorted by time and then by the order of `geo`
  gi <- attr(res, "gi_star")$gi_star
  tau <- vapply(
    ids,
    function(i) as.numeric(Kendall::MannKendall(gi[df$id == i])$tau),
    numeric(1)
  )

  expect_equal(res$location, ids)
  expect_equal(as.numeric(res$tau), unname(tau))
})
