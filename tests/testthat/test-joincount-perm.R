test_that("global_jc_perm() respects `alternative`", {
  geo <- sf::st_make_grid(
    sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 4, ymax = 4))),
    n = c(4, 4)
  )
  nb <- st_contiguity(geo, queen = FALSE)
  wt <- st_weights(nb, style = "B")
  fx <- factor(rep(c("a", "b"), each = 8))
  listw <- spdep::nb2listw(nb, style = "B")

  set.seed(1)
  res <- global_jc_perm(fx, nb, wt, alternative = "less", nsim = 99)
  set.seed(1)
  ref <- spdep::joincount.mc(fx, listw, nsim = 99, alternative = "less")

  expect_equal(res[[1]]$p.value, ref[[1]]$p.value)
  expect_equal(res[[2]]$p.value, ref[[2]]$p.value)
})
