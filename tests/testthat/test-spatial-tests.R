nb <- guerry_nb$nb
wt <- guerry_nb$wt
fit <- lm(crime_pers ~ literacy + wealth, data = guerry_nb)

lm_names <- c(
  "LM-Error",
  "LM-Lag",
  "Robust LM-Error",
  "Robust LM-Lag",
  "LM-SARMA"
)

test_that("spatial_tests() returns one row per test", {
  res <- spatial_tests(fit, nb, wt)

  expect_s3_class(res, "data.frame")
  expect_named(
    res,
    c("test", "estimate", "statistic", "df", "p.value", "spdep_name")
  )
  expect_identical(res$test, c("Moran's I (residuals)", lm_names))
  expect_identical(res$df, c(NA, 1, 1, 1, 1, 2))
  expect_identical(is.na(res$estimate), c(FALSE, rep(TRUE, 5)))
  expect_identical(is.na(res$spdep_name), c(TRUE, rep(FALSE, 5)))
})

test_that("spatial_tests() matches the published formulas", {
  # Anselin et al. (1996), written out with dense matrices
  res <- spatial_tests(fit, nb, wt)
  W <- wt_as_matrix(nb, wt)
  X <- model.matrix(fit)
  y <- model.response(model.frame(fit))
  e <- residuals(fit)
  n <- length(e)

  s2 <- sum(e^2) / n
  tr <- sum(diag(crossprod(W) + W %*% W))
  M <- diag(n) - X %*% solve(crossprod(X)) %*% t(X)
  wxb <- W %*% fitted(fit)
  nj <- (drop(t(wxb) %*% M %*% wxb) + tr * s2) / s2
  d_err <- drop(e %*% W %*% e) / s2
  d_lag <- drop(e %*% W %*% y) / s2

  robust_lag <- (d_lag - d_err)^2 / (nj - tr)
  expected <- c(
    d_err^2 / tr,
    d_lag^2 / nj,
    (d_err - tr / nj * d_lag)^2 / (tr - tr^2 / nj),
    robust_lag,
    d_err^2 / tr + robust_lag
  )

  expect_equal(res$statistic[-1], expected)
  expect_equal(
    res$p.value[-1],
    pchisq(expected, c(1, 1, 1, 1, 2), lower.tail = FALSE)
  )

  moran_i <- n / sum(W) * drop(e %*% W %*% e) / sum(e^2)
  expect_equal(res$estimate[1], moran_i)
  expect_equal(res$p.value[1], pnorm(res$statistic[1], lower.tail = FALSE))
})

test_that("spatial_tests() drops observations that lm() dropped", {
  x <- sf::st_drop_geometry(guerry)
  x$literacy[c(3, 40)] <- NA
  fit_na <- lm(crime_pers ~ literacy + wealth, data = x)

  keep <- !seq_len(nrow(x)) %in% c(3, 40)
  nb_sub <- spdep::subset.nb(nb, keep)

  expect_equal(
    spatial_tests(fit_na, nb, wt),
    spatial_tests(
      lm(crime_pers ~ literacy + wealth, data = x[keep, ]),
      nb_sub,
      st_weights(nb_sub)
    )
  )
})

test_that("spatial_tests() needs allow_zero when there are islands", {
  nb_island <- nb
  nb_island[[1]] <- 0L
  nb_island[-1] <- lapply(nb_island[-1], function(.x) .x[.x != 1L])
  wt_island <- st_weights(nb_island, allow_zero = TRUE)

  res <- suppressWarnings(spatial_tests(fit, nb_island, wt_island))
  expect_true(all(is.na(res$statistic)))

  res <- spatial_tests(fit, nb_island, wt_island, allow_zero = TRUE)
  expect_false(anyNA(res$statistic))
})

test_that("spatial_tests() rejects unsupported models", {
  x <- sf::st_drop_geometry(guerry)

  expect_error(spatial_tests(x$crime_pers, nb, wt), "must be a linear model")
  expect_error(
    spatial_tests(glm(crime_pers ~ wealth, data = x), nb, wt),
    "must be a linear model"
  )
  expect_error(
    spatial_tests(lm(crime_pers ~ wealth, x, weights = pop1831), nb, wt),
    "weights or an offset"
  )
  expect_error(
    spatial_tests(lm(crime_pers ~ wealth, x, offset = literacy), nb, wt),
    "weights or an offset"
  )
})

test_that("harmonise_lm_names() handles every spdep spelling", {
  current <- c("RSerr", "RSlag", "adjRSerr", "adjRSlag", "SARMA")
  former <- c("LMerr", "LMlag", "RLMerr", "RLMlag", "SARMA")

  expect_identical(harmonise_lm_names(current), lm_names)
  expect_identical(harmonise_lm_names(former), lm_names)
  expect_identical(harmonise_lm_names(paste0("GNM_", current)), lm_names)
  expect_error(harmonise_lm_names(c("RSerr", "new_test")), "new_test")
})
