# creates the parts of a spatial_tests() result that the decision rule uses
fake_tests <- function(err, lag, robust_err, robust_lag) {
  p <- c(err, lag, robust_err, robust_lag)
  data.frame(
    test = c("LM-Error", "LM-Lag", "Robust LM-Error", "Robust LM-Lag"),
    statistic = qchisq(p, 1, lower.tail = FALSE),
    p.value = p,
    stringsAsFactors = FALSE
  )
}

test_that("select_spatial_model() works with spatial_tests()", {
  fit <- lm(crime_pers ~ literacy + wealth, data = guerry_nb)
  tests <- spatial_tests(fit, guerry_nb$nb, guerry_nb$wt)
  res <- select_spatial_model(tests)

  expect_s3_class(res, "data.frame")
  expect_named(res, c("model", "branch", "alpha"))
  expect_identical(nrow(res), 1L)
  expect_identical(res$alpha, 0.05)

  # the rule finds tests by name, not by position
  expect_identical(
    select_spatial_model(tests[rev(seq_len(nrow(tests))), ]),
    res
  )
})

test_that("select_spatial_model() follows every branch of the decision rule", {
  # all 16 combinations of significant (0.01) and not significant (0.5), apart
  # from when both robust tests decide, which is tested below
  res <- expand.grid(
    robust_lag = c(0.01, 0.5),
    robust_err = c(0.01, 0.5),
    lag = c(0.01, 0.5),
    err = c(0.01, 0.5)
  )[-1, ]
  res$model <- NA_character_
  for (i in seq_len(nrow(res))) {
    res$model[i] <- with(
      res[i, ],
      select_spatial_model(fake_tests(err, lag, robust_err, robust_lag))$model
    )
  }

  expect_identical(
    res$model,
    c(
      # both standard tests significant, so the robust tests decide
      c("SEM", "SAR", "Respecify"),
      # one or neither significant, so the robust tests are ignored
      rep("SEM", 4),
      rep("SAR", 4),
      rep("OLS", 4)
    )
  )
})

test_that("select_spatial_model() uses the larger of two significant robust tests", {
  res_err <- select_spatial_model(fake_tests(0.001, 0.001, 0.001, 0.02))
  res_lag <- select_spatial_model(fake_tests(0.001, 0.001, 0.02, 0.001))

  expect_identical(res_err$model, "SEM")
  expect_identical(res_lag$model, "SAR")
  expect_match(res_err$branch, "use caution")

  # p-values can both round to zero, so the statistics are compared
  tests <- fake_tests(0, 0, 0, 0)
  tests$statistic <- c(3000, 3000, 2000, 2500)
  expect_identical(select_spatial_model(tests)$model, "SAR")
})

test_that("select_spatial_model() describes the branch taken", {
  branch <- function(...) select_spatial_model(fake_tests(...))$branch

  expect_match(branch(0.5, 0.5, 0.5, 0.5), "Neither standard")
  expect_match(branch(0.01, 0.5, 0.5, 0.5), "Exactly one standard")
  expect_match(branch(0.01, 0.01, 0.01, 0.5), "one robust test significant")
  expect_match(branch(0.01, 0.01, 0.5, 0.5), "pathological")
})

test_that("select_spatial_model() uses alpha", {
  tests <- fake_tests(0.03, 0.5, 0.5, 0.5)

  expect_identical(select_spatial_model(tests)$model, "SEM")
  expect_identical(select_spatial_model(tests, alpha = 0.01)$model, "OLS")
  expect_identical(select_spatial_model(tests, alpha = 0.01)$alpha, 0.01)
  # a p-value equal to alpha is not significant
  expect_identical(select_spatial_model(tests, alpha = 0.03)$model, "OLS")

  expect_error(select_spatial_model(tests, alpha = 5), "between 0 and 1")
  expect_error(select_spatial_model(tests, alpha = NA_real_), "between 0 and 1")
  expect_error(select_spatial_model(tests, alpha = "0.05"), "between 0 and 1")
  expect_error(select_spatial_model(tests, c(0.01, 0.05)), "between 0 and 1")
})

test_that("select_spatial_model() rejects unusable tests", {
  tests <- fake_tests(0.01, 0.01, 0.01, 0.5)

  expect_error(select_spatial_model("LM-Error"), "must be a data frame")
  expect_error(select_spatial_model(tests[, 1:2]), "must be a data frame")
  expect_error(select_spatial_model(tests[-4, ]), "Robust LM-Lag")
  # results for more than one model
  expect_error(select_spatial_model(rbind(tests, tests)), "exactly one row")

  # what spatial_tests() returns when there are islands
  tests$p.value <- NA_real_
  expect_error(select_spatial_model(tests), "allow_zero = TRUE")
})
