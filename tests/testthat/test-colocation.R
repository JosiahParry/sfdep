# 20 points on a line, each has the two nearest points as neighbors
geo <- sf::st_sfc(lapply(1:20, function(x) sf::st_point(c(x, 0))))
nb <- suppressWarnings(st_knn(geo, 2))

test_that("pairwise_colocation() has no p-values of 0", {
  # the categories are completely separated
  A <- rep(c("a", "b"), each = 10)
  set.seed(1)
  res <- pairwise_colocation(A, A, nb, nsim = 99)

  expect_equal(res["a", "p_sim_a"], 0.01)
  expect_equal(res["b", "p_sim_b"], 0.01)
  expect_gte(min(res[, c("p_sim_a", "p_sim_b")]), 0.01)
})

test_that("local_colocation() counts permutations without the category", {
  # 60 points on a line with four neighbors, one point is "rare"
  geo <- sf::st_sfc(lapply(1:60, function(x) sf::st_point(c(x, 0))))
  nb <- st_knn(geo, 4)
  # there is a warning that the observation itself is not included
  wt <- suppressWarnings(
    st_kernel_weights(nb, geo, "gaussian", adaptive = TRUE)
  )
  B <- rep("common", 60)
  B[5] <- "rare"
  set.seed(1)
  res <- local_colocation(rep("a", 60), B, nb, wt, nsim = 499)

  # "rare" is the most distant neighbor of the first point, so its quotient is
  # exceeded whenever "rare" is one of the four permuted neighbors. Without the
  # permutations that do not contain "rare", the lower tail would be used
  # instead. The expected p-value is 4 / 59 = 0.07 instead of 1 / 59 = 0.02.
  expect_gt(res$p_sim_rare[1], 0.04)
  expect_lt(res$p_sim_rare[1], 0.1)

  # locations without the category have no value
  expect_true(is.na(res$rare[20]))
  expect_true(is.na(res$p_sim_rare[20]))
})
