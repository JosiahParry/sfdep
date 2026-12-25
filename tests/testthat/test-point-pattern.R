test_that("point pattern functions use points on the surface of polygons", {
  square <- function(x, y) {
    sf::st_polygon(list(cbind(x + c(0, 1, 1, 0, 0), y + c(0, 0, 1, 1, 0))))
  }
  polys <- sf::st_sfc(square(0, 0), square(4, 1), square(1, 5))
  # the point on the surface of a square is its center
  pts <- sf::st_sfc(lapply(
    list(c(0.5, 0.5), c(4.5, 1.5), c(1.5, 5.5)),
    sf::st_point
  ))

  suppressMessages({
    # squared distances to the mean center (13 / 6, 5 / 2) sum to 68 / 3
    expect_equal(std_distance(polys), sqrt(68 / 9))
    expect_equal(std_dev_ellipse(polys), std_dev_ellipse(pts))
    expect_equal(
      std_dev_ellipse(sf::st_sf(geometry = polys)),
      std_dev_ellipse(pts)
    )
    expect_equal(center_median(polys), center_median(pts))
    if (requireNamespace("pracma", quietly = TRUE)) {
      expect_equal(euclidean_median(polys), euclidean_median(pts))
    }
  })
})
