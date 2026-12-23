#' Select a Spatial Regression Model
#'
#' Applies the spatial regression decision rule from Anselin (2005) to the
#' results of [spatial_tests()]. The rule uses the Lagrange multiplier (LM) tests
#' to recommend keeping the ordinary least squares (OLS) model, or fitting a
#' spatial error or spatial lag model instead.
#'
#' @details
#'
#' The rule starts with the standard tests, `LM-Error` and `LM-Lag`. The robust
#' tests are only considered when both of the standard tests are significant.
#'
#' | **Standard tests** | **Robust tests** | **Model** |
#' |:-------------------|:-----------------|:----------|
#' | Neither significant | Not used | `OLS` |
#' | Only `LM-Error` significant | Not used | `SEM` |
#' | Only `LM-Lag` significant | Not used | `SAR` |
#' | Both significant | Only `Robust LM-Error` significant | `SEM` |
#' | Both significant | Only `Robust LM-Lag` significant | `SAR` |
#' | Both significant | Both significant | The one with the larger robust statistic |
#' | Both significant | Neither significant | `Respecify` |
#'
#' A test is significant when its p-value is less than `alpha`.
#'
#' The last two rows need care. When both robust tests are significant, try other
#' weights and revisit the variables in the model before relying on the
#' recommendation. When neither is significant, the likely problem is the
#' non-spatial part of the model, which should be fixed before fitting a spatial
#' model.
#'
#' The rule only chooses between these models. It does not consider others, such
#' as the spatial Durbin model, and it does not use Moran's I or `LM-SARMA`. The
#' recommendation also depends on the neighbors and weights, so it is worth
#' checking whether it holds for other reasonable choices.
#'
#' @param tests a data frame as created by [spatial_tests()].
#' @param alpha the significance level, a single number between 0 and 1. Default
#'   `0.05`.
#'
#' @references
#' Anselin, L. (2005). *Exploring Spatial Data with GeoDa: A Workbook*, Figure
#' 23.24, p. 199. Center for Spatially Integrated Social Science.
#' <https://geodacenter.github.io/docs/geodaworkbook.pdf>
#'
#' @seealso [spatial_tests()] to create `tests`. The recommended model can be fit
#'   with `errorsarlm()` (`SEM`) or `lagsarlm()` (`SAR`) from the spatialreg
#'   package.
#' @export
#' @examples
#' nb <- guerry_nb$nb
#' wt <- guerry_nb$wt
#' fit <- lm(crime_pers ~ literacy + wealth, data = guerry_nb)
#' tests <- spatial_tests(fit, nb, wt)
#' select_spatial_model(tests)
#' @returns
#' A data frame with one row and the columns:
#'
#' - `model`: the recommended model. One of `"OLS"`, `"SEM"` (spatial error
#'   model), `"SAR"` (spatial lag model), or `"Respecify"`
#' - `branch`: a description of the test results that led to the recommendation
#' - `alpha`: the significance level used
select_spatial_model <- function(tests, alpha = 0.05) {
  if (
    !is.numeric(alpha) || length(alpha) != 1 || !isTRUE(alpha > 0 & alpha < 1)
  ) {
    cli::cli_abort("{.arg alpha} must be a single number between 0 and 1.")
  }

  required_cols <- c("test", "statistic", "p.value")
  if (!is.data.frame(tests) || !all(required_cols %in% names(tests))) {
    cli::cli_abort(
      "{.arg tests} must be a data frame created by {.fn spatial_tests}."
    )
  }

  needed <- c("LM-Error", "LM-Lag", "Robust LM-Error", "Robust LM-Lag")
  n_rows <- vapply(needed, function(.x) sum(tests$test %in% .x), integer(1))

  if (any(n_rows != 1)) {
    cli::cli_abort(
      "{.arg tests} must have exactly one row for {.val {needed[n_rows != 1]}}."
    )
  }

  rows <- match(needed, tests$test)
  p <- stats::setNames(tests$p.value[rows], needed)
  stat <- stats::setNames(tests$statistic[rows], needed)

  if (anyNA(p) || anyNA(stat)) {
    cli::cli_abort(c(
      "{.arg tests} must not have missing results for the LM tests.",
      "i" = "If there are observations without neighbors, use {.code allow_zero = TRUE} in {.fn spatial_tests}."
    ))
  }

  # is each test significant?
  lm_err <- p[["LM-Error"]] < alpha
  lm_lag <- p[["LM-Lag"]] < alpha
  r_err <- p[["Robust LM-Error"]] < alpha
  r_lag <- p[["Robust LM-Lag"]] < alpha

  # walk down the tree in Figure 23.24 of Anselin (2005)
  if (!lm_err && !lm_lag) {
    model <- "OLS"
    branch <- "Neither standard LM test significant"
  } else if (xor(lm_err, lm_lag)) {
    model <- if (lm_err) "SEM" else "SAR"
    branch <- "Exactly one standard LM test significant"
  } else if (xor(r_err, r_lag)) {
    model <- if (r_err) "SEM" else "SAR"
    branch <- "Both standard tests significant; one robust test significant"
  } else if (r_err && r_lag) {
    err_larger <- stat[["Robust LM-Error"]] >= stat[["Robust LM-Lag"]]
    model <- if (err_larger) "SEM" else "SAR"
    branch <- "Both robust tests significant: larger statistic, use caution"
  } else {
    model <- "Respecify"
    branch <- "Both standard tests significant; neither robust test (pathological)"
  }

  data.frame(
    model = model,
    branch = branch,
    alpha = alpha,
    stringsAsFactors = FALSE
  )
}
