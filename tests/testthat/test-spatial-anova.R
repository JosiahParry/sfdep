skip_if_not_installed("spatialreg")

nb <- guerry_nb$nb
wt <- guerry_nb$wt
x <- guerry_nb$literacy
group <- guerry_nb$region

test_that("spatial_anova() returns the results of stats and spdep", {
  res <- spatial_anova(x, group, nb, wt)
  fit <- lm(x ~ group)
  expected <- anova(fit)

  expect_named(
    res,
    c("test", "estimate", "statistic", "df", "df_residual", "p.value")
  )
  expect_equal(res$statistic[1], expected$`F value`[1])
  expect_equal(res$p.value[1], expected$`Pr(>F)`[1])
  expect_equal(res$df_residual, c(80, NA, NA))
  expect_equal(res$estimate[1], summary(fit)$r.squared)

  moran <- spdep::lm.morantest(fit, recreate_listw(nb, wt))
  expect_equal(res$estimate[2], moran$estimate[[1]])
  expect_equal(res$p.value[2], moran$p.value[[1]])
})

test_that("spatial_anova() compares spatial models with and without groups", {
  listw <- recreate_listw(nb, wt)

  for (model in c("error", "lag")) {
    fit_spatial <- switch(
      model,
      error = spatialreg::errorsarlm,
      lag = spatialreg::lagsarlm
    )
    full <- fit_spatial(x ~ group, listw = listw)
    null <- fit_spatial(x ~ 1, listw = listw)
    statistic <- 2 * (as.numeric(logLik(full)) - as.numeric(logLik(null)))

    res <- spatial_anova(x, group, nb, wt, model = model)
    expect_equal(res$test[3], sprintf("Spatial ANOVA (%s)", model))
    expect_equal(res$statistic[3], statistic)
    expect_equal(res$df[3], 4)
    expect_equal(res$p.value[3], pchisq(statistic, 4, lower.tail = FALSE))
    expect_equal(res$estimate[3], c(full$lambda, full$rho)[[1]])
    expect_equal(coef(attr(res, "fit")), coef(full))
  }
})

test_that("spatial_anova() does not depend on the unit or on unused groups", {
  res <- spatial_anova(x, group, nb, wt)
  expect_equal(spatial_anova(x / 100, group, nb, wt)$p.value, res$p.value)

  more_levels <- factor(group, c(levels(group), "unused"))
  expect_equal(spatial_anova(x, more_levels, nb, wt)$p.value, res$p.value)
  expect_equal(spatial_anova(x, as.character(group), nb, wt)$p.value, res$p.value)
})

test_that("spatial_anova() checks its input", {
  expect_error(spatial_anova(group, group, nb, wt), "must be numeric")
  expect_error(spatial_anova(x[-1], group, nb, wt), "same length")
  expect_error(spatial_anova(c(NA, x[-1]), group, nb, wt), "missing values")
  expect_error(spatial_anova(x, rep("a", 85), nb, wt), "two groups")
  expect_error(spatial_anova(x, group, nb, wt, model = "durbin"), "model")
})
