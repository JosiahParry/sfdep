test_that("ellipse() rotates counterclockwise in degrees", {
  e90 <- ellipse(x = 1, y = 2, sx = 3, sy = 1, rotation = 90, n = 4)
  expect_equal(unname(e90[1, ]), c(1, 5), tolerance = 1e-12)
  expect_equal(unname(e90[2, ]), c(0, 2), tolerance = 1e-12)

  e30 <- ellipse(x = 0, y = 0, sx = 2, sy = 1, rotation = 30, n = 4)
  expect_equal(
    unname(e30[1, ]),
    c(2 * cos(pi / 6), 2 * sin(pi / 6)),
    tolerance = 1e-12
  )

  e_neg30 <- ellipse(x = 0, y = 0, sx = 2, sy = 1, rotation = -30, n = 4)
  expect_equal(
    unname(e_neg30[1, ]),
    c(2 * cos(-pi / 6), 2 * sin(-pi / 6)),
    tolerance = 1e-12
  )
})

test_that("st_ellipse() matches ellipse() counterclockwise convention", {
  pt <- sf::st_sfc(sf::st_point(c(1, 2)))
  expected <- ellipse(x = 1, y = 2, sx = 3, sy = 1, rotation = 30, n = 20)
  actual <- sf::st_coordinates(
    st_ellipse(pt, sx = 3, sy = 1, rotation = 30, n = 20)
  )[, 1:2]
  expect_equal(unname(actual), unname(expected), tolerance = 1e-12)
})

test_that("st_ellipse() aligns with std_dev_ellipse() when theta is negated", {
  major_alignment <- function(df) {
    d_sf <- sf::st_as_sf(df, coords = c("x", "y"))
    sde <- std_dev_ellipse(d_sf)
    ctr <- as.numeric(sf::st_coordinates(sde))
    pc1 <- stats::prcomp(df)[["rotation"]][, 1]

    dot_for <- function(rot) {
      elip <- st_ellipse(sde, sde[["sx"]], sde[["sy"]], rot, n = 360)
      pts <- sweep(sf::st_coordinates(elip)[, 1:2], 2, ctr)
      vec <- pts[which.max(rowSums(pts^2)), ]
      vec <- vec / sqrt(sum(vec^2))
      abs(sum(vec * pc1))
    }

    list(
      sx = sde[["sx"]],
      sy = sde[["sy"]],
      neg_dot = dot_for(-sde[["theta"]]),
      pos_dot = dot_for(sde[["theta"]])
    )
  }

  # Example dataset from issue #56 (PySAL repro)
  pysal_df <- data.frame(
    x = c(
      66.22,
      22.52,
      31.01,
      9.47,
      30.78,
      75.21,
      79.26,
      8.23,
      98.73,
      89.78,
      65.19,
      54.46
    ),
    y = c(
      32.54,
      22.39,
      81.21,
      31.02,
      60.10,
      58.93,
      7.68,
      39.93,
      77.17,
      42.53,
      92.08,
      8.48
    )
  )
  t_vals <- c(-3, -2, -1, 0, 1, 2, 3)
  offsets <- c(0.1, -0.1, 0.2, -0.2, 0.1, -0.1, 0.0)
  cases <- list(
    pysal_df,
    data.frame(x = t_vals, y = t_vals + offsets),
    data.frame(x = t_vals, y = -2 * t_vals + offsets)
  )

  for (df in cases) {
    res <- major_alignment(df)
    expect_gt(res$sy, res$sx)
    expect_equal(res$neg_dot, 1, tolerance = 1e-4)
    expect_lt(res$pos_dot, 0.7)
  }
})
