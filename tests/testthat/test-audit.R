test_that("audit_pvalues catches zero formatting, inconsistencies, and decision errors", {
  tbl <- data.frame(
    test = c("t", "chi2", "t", "f", "z"),
    stat = c(2.042, 14.2, 1.50, 4.10, 4.00),
    df1 = c(30, 1, 20, 2, NA),
    df2 = c(NA, NA, NA, 40, NA),
    p = c("0.050", "0.000", "0.032", "0.024", "< .001"),
    stringsAsFactors = FALSE
  )
  res <- audit_pvalues(tbl)
  expect_s3_class(res, "statlint_pvalue_audit")
  expect_equal(res$status[1], "OK")
  expect_equal(res$status[2], "FORMAT_ERROR")
  expect_true(grepl("ZERO_PVALUE", res$flags[2]))
  expect_equal(res$status[3], "DECISION_ERROR")
  expect_true(grepl("DECISION_ERROR", res$flags[3]))
  expect_equal(res$status[4], "OK")
  expect_equal(res$status[5], "OK")
})

test_that("audit_pvalues catches out-of-range and invalid test stats", {
  tbl <- data.frame(
    test = c("chi2", "t"),
    stat = c(-2.0, 2.0),
    df1 = c(1, 0),
    p = c("1.20", "0.05"),
    stringsAsFactors = FALSE
  )
  res <- audit_pvalues(tbl)
  expect_true(grepl("OUT_OF_RANGE", res$flags[1]))
  expect_true(grepl("INVALID_STAT", res$flags[1]))
  expect_true(grepl("INVALID_DF", res$flags[2]))
})

test_that("noise_floor computes expected MDE and shrinks with n", {
  nf <- noise_floor(n = c(100, 1000), p = 0.5, discordance = 0.10)
  expect_s3_class(nf, "statlint_noise_floor")
  z_sum <- stats::qnorm(0.975) + stats::qnorm(0.80)
  expect_equal(nf$mde_two_sample[2], z_sum * sqrt(2 * 0.25 / 1000), tolerance = 1e-12)
  expect_equal(nf$mde_paired[2], z_sum * sqrt(0.10 / 1000), tolerance = 1e-12)
  expect_true(nf$wilson_half_width[2] < nf$wilson_half_width[1])
  expect_true(nf$mde_two_sample[2] < nf$mde_two_sample[1])
})
