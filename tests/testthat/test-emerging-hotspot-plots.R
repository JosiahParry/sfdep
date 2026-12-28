# four squares and five time periods, the IDs are not in alphabetical order
squares <- sf::st_make_grid(
  sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 2, ymax = 2))),
  n = 2
)
geo <- sf::st_sf(id = c("a", "b", "c", "d"), geometry = squares)
df <- expand.grid(id = geo$id, time = 1:5, stringsAsFactors = FALSE)
df$value <- seq_len(nrow(df))
cube <- spacetime(df, geo, "id", "time")

# written by hand to keep the tests independent of the simulation
ehsa <- data.frame(
  location = geo$id,
  tau = c(0.9, -0.8, 0.1, 0),
  p_value = c(0.01, 0.01, 0.5, 0.9),
  classification = c(
    "intensifying hotspot",
    "intensifying coldspot",
    "no pattern detected",
    "no pattern detected"
  )
)
attr(ehsa, "gi_star") <- data.frame(
  gi_star = rep(c(3, -3, 1, -1), 5) + rep(1:5 / 10, each = 4),
  p_sim = rep(c(0.01, 0.01, 0.3, 0.3), 5)
)

test_that("plot_ehsa_map() keeps results at their location", {
  skip_if_not_installed("ggplot2", "3.4.0")

  res <- plot_ehsa_map(ehsa[4:1, ], cube)

  expect_s3_class(res, "ggplot")
  expect_equal(res$data$location, geo$id)
  expect_equal(as.character(res$data$classification), ehsa$classification)
  expect_equal(sf::st_geometry(res$data), sf::st_geometry(geo))
  fill <- ggplot2::layer_data(res)$fill
  expect_equal(fill, c("#67000D", "#08306B", "grey90", "grey90"))
})

test_that("plot_ehsa_map() works with points and an active geometry", {
  skip_if_not_installed("ggplot2", "3.4.0")

  points <- sf::st_set_geometry(geo, sf::st_centroid(sf::st_geometry(geo)))
  x <- activate(spacetime(df, points, "id", "time"), "geometry")

  colour <- ggplot2::layer_data(plot_ehsa_map(ehsa, x))$colour
  expect_equal(colour, c("#67000D", "#08306B", "grey90", "grey90"))
})

test_that("all classifications have a color", {
  expect_setequal(names(ehsa_colors()), names(fxs))
})

test_that("plot_ehsa_trend() assigns the local Gi* to location and time", {
  skip_if_not_installed("ggplot2", "3.4.0")

  res <- plot_ehsa_trend(ehsa, cube)$data
  expect_equal(nrow(res), 20)
  expect_equal(res$time, rep(1:5, each = 4))
  expect_equal(res$gi_star[res$location == "b"], -3 + 1:5 / 10)
  expect_equal(as.character(res$cluster[res$location == "a"]), rep("hot spot", 5))
  expect_true(all(is.na(res$cluster[res$location == "c"])))
  expect_equal(as.character(res$panel), as.character(res$classification))
})

test_that("plot_ehsa_trend() draws the requested locations in order", {
  skip_if_not_installed("ggplot2", "3.4.0")

  res <- plot_ehsa_trend(ehsa, cube, locations = c("c", "a"))
  expect_setequal(res$data$location, c("a", "c"))
  expect_equal(
    levels(res$data$panel),
    c(
      "c\nno pattern detected (tau = 0.10)",
      "a\nintensifying hotspot (tau = 0.90)"
    )
  )
  expect_error(plot_ehsa_trend(ehsa, cube, "z"), "Can't find location")
})

test_that("the plots check their input", {
  skip_if_not_installed("ggplot2", "3.4.0")

  expect_error(plot_ehsa_map(geo, cube), "emerging_hotspot_analysis")
  expect_error(plot_ehsa_map(ehsa, geo), "spacetime")
  expect_error(plot_ehsa_map(ehsa[1:2, ], cube), "no result for 2 locations")

  no_gi <- ehsa
  attr(no_gi, "gi_star") <- NULL
  expect_error(plot_ehsa_trend(no_gi, cube), "include_gi = TRUE")
})
