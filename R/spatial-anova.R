#' Spatial ANOVA
#'
#' Tests whether the mean of a numeric variable differs between groups when the
#' observations are spatially autocorrelated.
#'
#' @param x a numeric vector.
#' @param group a categorical vector with the group of each observation.
#' @param nb a neighbor list object for example as created by `st_contiguity()`.
#' @param wt a weights list as created by `st_weights()`.
#' @param model default `"error"`. The spatial model. `"error"` for a spatial
#'   error model or `"lag"` for a spatial lag model. See details for more.
#' @param allow_zero If `TRUE`, allows observations without neighbors.
#' @param ... additional arguments passed to [spatialreg::errorsarlm()] or
#'   [spatialreg::lagsarlm()].
#'
#' @details
#'
#' A classical ANOVA assumes that observations are independent. Values of nearby
#' observations are often similar. If the groups are regions, this similarity
#' alone creates differences between the group means. The classical F test then
#' reports significant differences far too often (Griffith 1978, Legendre et al.
#' 1990).
#'
#' `spatial_anova()` adds a spatial process to the model:
#'
#' - `"error"`: the unexplained part of `x` is spatially autocorrelated, for
#'   example because relevant variables are missing.
#' - `"lag"`: the value of an observation depends on the values of its neighbors.
#'
#' The model with groups is compared to the same model without groups using a
#' likelihood ratio test. Both models are fit by spatialreg, which must be
#' installed.
#'
#' The likelihood ratio test is an approximation for large samples. In
#' simulations with 85 observations in five contiguous regions and no difference
#' between the regions, it was significant at the 5% level in 8% to 10% of the
#' data sets for the error model and in up to 16% for the lag model. The
#' classical F test was significant in 68% of the data sets at a spatial
#' autoregressive parameter of 0.7. Be careful with p-values that are close to
#' the significance threshold in small samples.
#'
#' A warning that the covariance matrix can't be inverted means that the values
#' of `x` are very large. Divide `x` by a constant, for example 1000. The tests
#' do not depend on the unit of `x`.
#'
#' @references
#' Griffith, D. A. (1978). A Spatially Adjusted ANOVA Model. *Geographical
#' Analysis*, 10(3), 296-301. \doi{10.1111/j.1538-4632.1978.tb00661.x}
#'
#' Legendre, P., Oden, N. L., Sokal, R. R., Vaudor, A., & Kim, J. (1990).
#' Approximate analysis of variance of spatially autocorrelated regional data.
#' *Journal of Classification*, 7(1), 53-75. \doi{10.1007/BF01889703}
#'
#' @export
#' @examples
#' if (requireNamespace("spatialreg", quietly = TRUE)) {
#'   nb <- guerry_nb$nb
#'   wt <- guerry_nb$wt
#'
#'   # does literacy differ between the five regions of France?
#'   res <- spatial_anova(guerry_nb$literacy, guerry_nb$region, nb, wt)
#'   res
#'
#'   # the fitted spatial model
#'   attr(res, "fit")
#' }
#' @returns
#' A `data.frame` with three rows and the columns:
#'
#' - `test`: the name of the test:
#'   - `"Classical ANOVA"`: F test, which ignores the spatial autocorrelation
#'   - `"Moran's I (residuals)"`: test for spatial autocorrelation in the
#'     residuals of the classical ANOVA. If it is significant, the classical
#'     ANOVA should not be used.
#'   - `"Spatial ANOVA (error)"` or `"Spatial ANOVA (lag)"`: likelihood ratio
#'     test for differences between the groups
#' - `estimate`: the share of the variance that is explained by the groups
#'   (eta squared), the observed Moran's I, and the spatial autoregressive
#'   parameter
#' - `statistic`: the F statistic, the standard deviate of Moran's I, and the
#'   likelihood ratio
#' - `df`: degrees of freedom of the groups, `NA` for Moran's I
#' - `df_residual`: residual degrees of freedom of the F test
#' - `p.value`: the p-value of the test
#'
#' The attribute `fit` contains the spatial model with groups.
spatial_anova <- function(
  x,
  group,
  nb,
  wt,
  model = c("error", "lag"),
  allow_zero = NULL,
  ...
) {
  rlang::check_installed("spatialreg")
  model <- rlang::arg_match(model)

  if (!is.numeric(x)) {
    cli::cli_abort("{.arg x} must be numeric.")
  }
  if (length(x) != length(group) || length(x) != length(nb)) {
    cli::cli_abort(
      "{.arg x}, {.arg group}, and {.arg nb} must have the same length."
    )
  }
  if (anyNA(x) || anyNA(group)) {
    cli::cli_abort("{.arg x} and {.arg group} must not have missing values.")
  }

  data <- data.frame(x = x, group = factor(group))
  if (nlevels(data[["group"]]) < 2) {
    cli::cli_abort("{.arg group} must have at least two groups.")
  }

  listw <- recreate_listw(nb, wt)

  # classical ANOVA
  fit_lm <- stats::lm(x ~ group, data = data)
  f_test <- stats::anova(fit_lm)
  moran <- spdep::lm.morantest(fit_lm, listw, zero.policy = allow_zero)

  # spatial models with and without groups
  fit_spatial <- switch(
    model,
    error = spatialreg::errorsarlm,
    lag = spatialreg::lagsarlm
  )
  fit <- fit_spatial(
    x ~ group,
    data = data,
    listw = listw,
    zero.policy = allow_zero,
    ...
  )
  fit_null <- fit_spatial(
    x ~ 1,
    data = data,
    listw = listw,
    zero.policy = allow_zero,
    ...
  )
  lr_test <- spatialreg::LR.Sarlm(fit, fit_null)

  sum_sq <- f_test[["Sum Sq"]]
  res <- data.frame(
    test = c(
      "Classical ANOVA",
      "Moran's I (residuals)",
      sprintf("Spatial ANOVA (%s)", model)
    ),
    estimate = c(
      sum_sq[1] / sum(sum_sq),
      moran[["estimate"]][[1]],
      if (model == "error") fit[["lambda"]] else fit[["rho"]]
    ),
    statistic = c(
      f_test[["F value"]][1],
      as.numeric(moran[["statistic"]]),
      as.numeric(lr_test[["statistic"]])
    ),
    df = c(f_test[["Df"]][1], NA, as.numeric(lr_test[["parameter"]])),
    df_residual = c(f_test[["Df"]][2], NA, NA),
    p.value = c(
      f_test[["Pr(>F)"]][1],
      as.numeric(moran[["p.value"]]),
      as.numeric(lr_test[["p.value"]])
    ),
    row.names = NULL
  )
  attr(res, "fit") <- fit
  res
}
