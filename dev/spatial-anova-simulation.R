# Type I error of the tests in `spatial_anova()` without a difference between
# the groups. Creates the table in vignettes/articles/spatial-anova.Rmd.
#
# Usage: Rscript dev/spatial-anova-simulation.R [number of data sets]
# The default of 3000 data sets takes about one minute.
#
# The likelihoods are calculated here because it is about 100 times faster than
# fitting the models with spatialreg. They are compared to spatialreg first.

library(sfdep)

args <- commandArgs(TRUE)
nsim <- if (length(args) > 0) as.integer(args[1]) else 3000L

n <- nrow(guerry_nb)
listw <- recreate_listw(guerry_nb$nb, guerry_nb$wt)
W <- spdep::listw2mat(listw)
eigenvalues <- Re(spatialreg::eigenw(listw))
limits <- 0.9999 / range(eigenvalues)

regions <- droplevels(guerry_nb$region)
set.seed(1)
groups <- list(regions = regions, scattered = sample(regions))

# maximum of the concentrated log likelihood for a formula and a spatial model
log_lik <- function(formula, model) {
  y <- model.response(model.frame(formula))
  X <- model.matrix(formula)
  Wy <- drop(W %*% y)
  WX <- W %*% X
  concentrated <- function(rho) {
    X_rho <- if (model == "error") X - rho * WX else X
    s2 <- mean(.lm.fit(X_rho, y - rho * Wy)$residuals^2)
    sum(log(1 - rho * eigenvalues)) - n / 2 * (log(2 * pi * s2) + 1)
  }
  optimize(concentrated, limits, maximum = TRUE, tol = 1e-6)$objective
}

lr_p_value <- function(y, group, model) {
  statistic <- 2 * (log_lik(y ~ group, model) - log_lik(y ~ 1, model))
  pchisq(statistic, nlevels(group) - 1, lower.tail = FALSE)
}

y <- guerry_nb$literacy
stopifnot(
  all.equal(
    lr_p_value(y, regions, "error"),
    spatial_anova(y, regions, guerry_nb$nb, guerry_nb$wt)$p.value[3],
    tolerance = 1e-4
  ),
  all.equal(
    lr_p_value(y, regions, "lag"),
    spatial_anova(y, regions, guerry_nb$nb, guerry_nb$wt, "lag")$p.value[3],
    tolerance = 1e-4
  )
)

settings <- data.frame(
  rho = c(0, 0.4, 0.7, 0.9, 0.7),
  groups = c("regions", "regions", "regions", "regions", "scattered")
)

rates <- Map(settings$rho, settings$groups, f = function(rho, layout) {
  set.seed(2)
  group <- groups[[layout]]
  A <- solve(diag(n) - rho * W)
  p_values <- replicate(nsim, {
    y <- drop(A %*% rnorm(n))
    c(
      f_test = anova(lm(y ~ group))[["Pr(>F)"]][1],
      error_model = lr_p_value(y, group, "error"),
      lag_model = lr_p_value(y, group, "lag")
    )
  })
  rowMeans(p_values < 0.05)
})

print(cbind(settings, round(do.call(rbind, rates), 3)), row.names = FALSE)
