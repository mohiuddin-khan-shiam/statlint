test_that("cohens_d computes exact Cohen's d and Hedges' g correction", {
  x <- c(10, 12, 14, 16, 18)
  y <- c(8, 10, 12, 14, 16)
  res <- cohens_d(x, y, paired = FALSE, hedges = TRUE)

  expect_s3_class(res, "statlint_effect_size")
  s_pooled <- sqrt((4 * stats::var(x) + 4 * stats::var(y)) / 8)
  expected_d <- (mean(x) - mean(y)) / s_pooled
  expected_j <- exp(lgamma(4) - 0.5 * log(4) - lgamma(3.5))

  expect_equal(res$cohens_d, expected_d, tolerance = 1e-12)
  expect_equal(res$correction_j, expected_j, tolerance = 1e-12)
  expect_equal(res$hedges_g, expected_j * expected_d, tolerance = 1e-12)
  expect_equal(res$estimate, res$hedges_g, tolerance = 1e-12)
  expect_true(res$ci_lower < res$estimate && res$estimate < res$ci_upper)
})

test_that("cohens_d handles paired design and zero variance", {
  x <- c(2, 4, 5, 7, 9)
  y <- c(1, 2, 4, 5, 6)
  res <- cohens_d(x, y, paired = TRUE, hedges = FALSE)
  diff_xy <- x - y
  expect_equal(res$cohens_d, mean(diff_xy) / stats::sd(diff_xy), tolerance = 1e-12)

  flat <- cohens_d(c(5, 5, 5), c(5, 5, 5))
  expect_equal(flat$cohens_d, 0)
  expect_true(is.na(flat$se))
})

test_that("smd_balance computes Austin SMDs for continuous and binary covariates", {
  df <- data.frame(
    treat = c(0, 0, 0, 0, 1, 1, 1, 1),
    age = c(40, 42, 39, 41, 40, 42, 39, 41),
    high_risk = c(0, 1, 0, 0, 0, 1, 1, 1)
  )
  bal <- smd_balance(df, treat = "treat", covariates = c("age", "high_risk"))
  expect_s3_class(bal, "statlint_balance")
  expect_equal(bal$smd[bal$variable == "age"], 0, tolerance = 1e-12)
  expect_true(bal$balanced[bal$variable == "age"])

  p1 <- 0.25
  p2 <- 0.75
  expected_bin_smd <- (p2 - p1) / sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / 2)
  expect_equal(bal$smd[bal$variable == "high_risk"], expected_bin_smd, tolerance = 1e-12)
  expect_false(bal$balanced[bal$variable == "high_risk"])
})
