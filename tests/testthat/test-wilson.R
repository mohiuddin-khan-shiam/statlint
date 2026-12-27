test_that("wilson_ci matches analytical values at boundaries and midpoint", {
  # x = 0, n = 10 => lower = 0, upper = z^2 / (n + z^2)
  z <- stats::qnorm(0.975)
  res0 <- wilson_ci(0, 10)
  expect_equal(res0$estimate, 0)
  expect_equal(res0$lower, 0, tolerance = 1e-12)
  expect_equal(res0$upper, z^2 / (10 + z^2), tolerance = 1e-12)

  # x = n = 10 => symmetric mirror
  res1 <- wilson_ci(10, 10)
  expect_equal(res1$estimate, 1)
  expect_equal(res1$upper, 1, tolerance = 1e-12)
  expect_equal(res1$lower, 1 - res0$upper, tolerance = 1e-12)

  # Midpoint symmetry
  res_mid <- wilson_ci(50, 100)
  expect_equal(res_mid$center, 0.5, tolerance = 1e-12)
  expect_equal(res_mid$lower + res_mid$upper, 1.0, tolerance = 1e-12)
})

test_that("wilson_ci supports vectorization, recycling, and custom conf.level", {
  res <- wilson_ci(c(10, 20), 40, conf.level = 0.90)
  expect_s3_class(res, "statlint_wilson")
  expect_equal(nrow(res), 2L)
  expect_true(all(res$conf.level == 0.90))
  res99 <- wilson_ci(c(10, 20), 40, conf.level = 0.99)
  expect_true(all(res99$width > res$width))
})

test_that("wilson_ci rejects invalid inputs", {
  expect_error(wilson_ci(-1, 10))
  expect_error(wilson_ci(11, 10))
  expect_error(wilson_ci(5, 0))
  expect_error(wilson_ci(1.5, 10))
  expect_error(wilson_ci(5, 10, conf.level = 1))
  expect_error(wilson_ci(c(1, 2), c(10, 20, 30)))
})
