test_that("compare_proportions matches stats::fisher.test and Newcombe CI", {
  res <- compare_proportions(42, 50, 30, 50)
  ft <- stats::fisher.test(matrix(c(42, 8, 30, 20), nrow = 2, byrow = TRUE))

  expect_s3_class(res, "statlint_prop_test")
  expect_equal(res$p_value, unname(ft$p.value), tolerance = 1e-12)
  expect_equal(res$odds_ratio, unname(as.numeric(ft$estimate)), tolerance = 1e-12)
  expect_equal(res$risk_diff, 0.24, tolerance = 1e-12)
  expect_equal(res$risk_ratio, 1.4, tolerance = 1e-12)
  expect_true(res$diff_ci_lower > -1 && res$diff_ci_lower < res$risk_diff)
  expect_true(res$diff_ci_upper > res$risk_diff && res$diff_ci_upper < 1)
  expect_equal(res$cohens_h, 2 * asin(sqrt(0.84)) - 2 * asin(sqrt(0.60)), tolerance = 1e-12)
})

test_that("compare_proportions handles zero-count edge cases", {
  res <- compare_proportions(5, 10, 0, 10)
  expect_true(is.infinite(res$risk_ratio))
  res_both_zero <- compare_proportions(0, 10, 0, 10)
  expect_true(is.na(res_both_zero$risk_ratio))
  expect_equal(res_both_zero$p_value, 1)
})

test_that("mcnemar_audit handles standard, tied, zero-discordant, and exact cases", {
  res <- mcnemar_audit(b = 18, c = 6, n = 200, correct = TRUE)
  expect_s3_class(res, "statlint_mcnemar")
  expect_equal(res$statistic, (11^2) / 24, tolerance = 1e-12)
  expect_equal(res$odds_ratio, 3.0, tolerance = 1e-12)
  expect_equal(res$net_gain, 0.06, tolerance = 1e-12)
  expect_equal(res$discordant_rate, 0.12, tolerance = 1e-12)

  # Tied discordant pairs yield chi2 = 0 and p = 1 even with correction
  tied <- mcnemar_audit(b = 10, c = 10, correct = TRUE)
  expect_equal(tied$statistic, 0)
  expect_equal(tied$asymp_p_value, 1)
  expect_equal(tied$exact_p_value, 1)

  # Zero discordant pairs
  zero <- mcnemar_audit(b = 0, c = 0, n = 50)
  expect_equal(zero$statistic, 0)
  expect_equal(zero$p_value, 1)
  expect_true(is.na(zero$odds_ratio))

  # Small count warning note and exact binomial match
  sm <- mcnemar_audit(b = 8, c = 2, exact = TRUE)
  expect_equal(sm$p_value, stats::binom.test(8, 10, p = 0.5)$p.value, tolerance = 1e-12)
  expect_true(nzchar(sm$note))
})

test_that("test wrappers validate inputs", {
  expect_error(compare_proportions(-1, 10, 5, 10))
  expect_error(mcnemar_audit(5, 5, n = 8))
  expect_error(mcnemar_audit(-1, 5))
})
