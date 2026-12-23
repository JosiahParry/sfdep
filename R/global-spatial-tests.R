#' Spatial Dependence Tests for a Linear Model
#'
#' Tests the residuals of an ordinary least squares regression for spatial
#' dependence. Computes Moran's I and the five Lagrange multiplier (LM) tests,
#' also known as Rao's score tests, and returns them together in one data frame.
#'
#' @details
#'
#' Moran's I is calculated with [spdep::lm.morantest()] and the LM tests with
#' [spdep::lm.RStests()]. Moran's I is a one-sided test for positive spatial
#' autocorrelation. It can show that the residuals are spatially dependent, but
#' not what kind of dependence is present. The LM tests each have a specific
#' alternative:
#'
#' - `LM-Error`: spatially autocorrelated errors
#' - `LM-Lag`: a missing spatially lagged dependent variable
#' - `Robust LM-Error`: spatial error, adjusted for the possible presence of a
#'   spatial lag
#' - `Robust LM-Lag`: spatial lag, adjusted for the possible presence of a
#'   spatial error
#' - `LM-SARMA`: both spatial error and spatial lag
#'
#' The robust tests should only be considered when both `LM-Error` and `LM-Lag`
#' are significant. See
#' [Anselin (2005, pp. 196-198)](https://geodacenter.github.io/docs/geodaworkbook.pdf)
#' for a worked example of how to interpret the tests.
#'
#' The LM tests expect row standardized weights, which is the default in
#' [st_weights()]. Other styles cause a warning. Observations that `lm()` drops
#' because of missing values are also dropped from the neighbors and weights.
#'
#' @param fit a linear model fit with [stats::lm()]. Models with weights or an
#'   offset are not supported.
#' @param nb a neighbor list object for example as created by [st_contiguity()].
#'   It must have one element for each row of the data used to fit the model, in
#'   the same order.
#' @param wt a weights list as created by [st_weights()].
#' @param allow_zero If `TRUE`, assigns zero as lagged value to zone without neighbors.
#'   If there are such zones and this is not `TRUE`, the results are `NA`.
#'
#' @references
#' Anselin, L. (2005). *Exploring Spatial Data with GeoDa: A Workbook*, pp.
#' 196-198. Center for Spatially Integrated Social Science.
#' <https://geodacenter.github.io/docs/geodaworkbook.pdf>
#'
#' Anselin, L., Bera, A. K., Florax, R. and Yoon, M. J. (1996). Simple diagnostic
#' tests for spatial dependence. *Regional Science and Urban Economics*, 26(1),
#' 77-104. \doi{10.1016/0166-0462(95)02111-6}
#'
#' @seealso [select_spatial_model()] to choose a model from the results.
#'   [global_moran_test()] to test a single variable rather than the residuals of
#'   a model.
#' @export
#' @examples
#' nb <- guerry_nb$nb
#' wt <- guerry_nb$wt
#' fit <- lm(crime_pers ~ literacy + wealth, data = guerry_nb)
#' spatial_tests(fit, nb, wt)
#' @returns
#' A data frame with one row per test and the columns:
#'
#' - `test`: the name of the test
#' - `estimate`: the observed Moran's I, `NA` for the LM tests
#' - `statistic`: the standard deviate of Moran's I or the chi-squared statistic
#'   of the LM tests
#' - `df`: degrees of freedom, `NA` for Moran's I
#' - `p.value`: the p-value of the test
#' - `spdep_name`: the name that spdep uses for the LM test, `NA` for Moran's I
spatial_tests <- function(fit, nb, wt, allow_zero = NULL) {
  if (!inherits(fit, "lm") || inherits(fit, c("glm", "mlm"))) {
    cli::cli_abort(
      "{.arg fit} must be a linear model fit with {.fn lm}, not an object of class {.cls {class(fit)}}."
    )
  }

  # spdep does not check for these but the LM tests are not valid with them
  if (!is.null(stats::weights(fit)) || !is.null(fit$offset)) {
    cli::cli_abort("{.arg fit} must not use weights or an offset.")
  }

  listw <- recreate_listw(nb, wt)
  moran <- spdep::lm.morantest(fit, listw, zero.policy = allow_zero)
  lm_tests <- unclass(
    spdep::lm.RStests(fit, listw, zero.policy = allow_zero, test = "all")
  )

  # pull a single unnamed number from each LM test
  pluck_dbl <- function(name) {
    vapply(lm_tests, function(.x) as.numeric(.x[[name]]), numeric(1))
  }

  data.frame(
    test = c("Moran's I (residuals)", harmonise_lm_names(names(lm_tests))),
    estimate = c(moran$estimate[[1]], rep(NA_real_, length(lm_tests))),
    statistic = c(as.numeric(moran$statistic), pluck_dbl("statistic")),
    df = c(NA_real_, pluck_dbl("parameter")),
    p.value = c(as.numeric(moran$p.value), pluck_dbl("p.value")),
    spdep_name = c(NA_character_, names(lm_tests)),
    row.names = NULL
  )
}

#' Harmonise Lagrange multiplier test names
#'
#' spdep has renamed its Lagrange multiplier tests over time, for example from
#' `LMerr` to `RSerr` and from `RLMerr` to `adjRSerr`. This converts either
#' spelling to one set of readable names. The `GNM_` prefix that spdep adds for
#' models created by `spatialreg::lmSLX()` is ignored.
#'
#' @param x a character vector of test names from [spdep::lm.RStests()].
#' @keywords internal
#' @returns a character vector the same length as `x`
harmonise_lm_names <- function(x) {
  lookup <- c(
    rserr = "LM-Error",
    lmerr = "LM-Error",
    rslag = "LM-Lag",
    lmlag = "LM-Lag",
    adjrserr = "Robust LM-Error",
    rlmerr = "Robust LM-Error",
    adjrslag = "Robust LM-Lag",
    rlmlag = "Robust LM-Lag",
    sarma = "LM-SARMA"
  )

  res <- unname(lookup[sub("^gnm_", "", tolower(x))])

  if (anyNA(res)) {
    cli::cli_abort(
      "Unrecognised LM test name{?s} returned by spdep: {.val {x[is.na(res)]}}."
    )
  }

  res
}
