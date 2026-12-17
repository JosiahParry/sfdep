test_that("local_g_perm", {
  set.seed(19870630)
  x <- guerry$crime_pers
  nb <- st_contiguity(guerry)
  wt <- st_weights(nb)

  res <- local_g_perm(x, nb, wt)

  # columns that are deterministic across spdep and R versions. spdep may add
  # columns (e.g. `p_folded_sim`, `skewness`, `kurtosis`) and the simulated
  # p-values (`p_sim`) depend on the spdep version, so neither is snapshotted.
  stable <- c("gi", "cluster", "e_gi", "var_gi", "std_dev", "p_value")

  # structure
  expect_true(all(c(stable, "p_sim") %in% names(res)))
  expect_equal(nrow(res), length(x))

  expect_snapshot(res[, stable])
  expect_true(all(res$p_sim >= 0 & res$p_sim <= 1))
})
