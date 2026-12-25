test_that("cube setters match numeric and factor location IDs by value", {
  skip_if_not_installed("zoo")

  geometry <- sf::st_sfc(lapply(1:3, function(i) sf::st_point(c(i, 0))))
  ids <- list(
    numeric = c(30, 10, 20),
    factor = factor(c("c", "a", "b"))
  )

  for (id in ids) {
    geo <- sf::st_sf(id = id, name = c("x", "y", "z"), geometry = geometry)
    geo$nb <- structure(list(2L, 3L, 1L), class = "nb")
    geo$wt <- list(0.1, 0.2, 0.3)
    df <- expand.grid(id = sort(id), time = 1:2)
    df$value <- 0
    x <- spacetime(df, geo, "id", "time")

    res <- set_col(x, "name")
    expect_equal(res$name, geo$name[match(res$id, geo$id)])
    expect_equal(spt_order(x)$id, rep(id, 2))
    expect_equal(unclass(set_nbs(x)$nb), rep(unclass(geo$nb), 2))
    expect_equal(set_wts(x)$wt, rep(geo$wt, 2))
  }
})
