test_that("a weakening cold spot is not an intensifying hotspot (#63)", {
  x <- data.frame(
    gi_star = c(-4.4, -4.1, -3.9, -3.6, -3.3, -3.1, -2.9, -2.8, -2.7, -2.6),
    p_sim = rep(0.01, 10)
  )
  res <- classify_hotspot(x, threshold = 0.05)
  expect_equal(res$classification, "diminishing coldspot")
})
