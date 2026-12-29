test_that("compare_lm", {
  # test 1
  x1 <- rnorm(193)
  x2 <- rnorm(193)
  y <- 0.3 + 0.2*x1 + 0.1*x2 + rnorm(193)
  dat <- data.frame(y, x1, x2)
  fit1 <- lm(y ~ 1, dat)
  fit2 <- lm(y ~ x1, dat)

  expect_equal(anova(fit1, fit2)["2", "F"], compare_lm(fit1, fit2)["F(PA-PC,n-PA)", "A vs. C"])

  n = 193
  pc = 1
  pa = 2
  ssec = sum(residuals(fit1)^2)
  ssea = sum(residuals(fit2)^2)

  expect_equal(compare_lm(fit1, fit2)[5, 3], compare_lm(fit1, fit2)[8, 3])
  expect_equal(compare_lm(fit1, fit2)[6, 3], compare_lm(fit1, fit2)[6, 4])
  expect_equal(compare_lm(fit1, fit2)[8, 3], compare_lm(fit1, fit2)[8, 4])
  expect_equal(compare_lm(fit1, fit2)[9, 3], compare_lm(fit1, fit2)[9, 4])
  expect_equal(compare_lm(fit1, fit2)[10, 3], compare_lm(fit1, fit2)[10, 4])
  expect_equal(compare_lm(fit1, fit2)[11, 3], compare_lm(fit1, fit2)[11, 4])
  expect_equal(compare_lm(fit1, fit2)[12, 3], compare_lm(fit1, fit2)[12, 4])
  expect_equal(compare_lm(fit1, fit2)[-c(5, 7), 4], compare_lm(n = n, pc = pc, pa = pa, ssec = ssec, ssea = ssea)[-c(5, 7), 4])

  fit3 <- lm(y ~ x1 + x2, dat)
  expect_equal(compare_lm(fit1, fit3)[5, 3], compare_lm(fit1, fit3)[8, 4])

  # test 2, error, lack arguments
  expect_error(compare_lm(fit1))
  expect_error(compare_lm(pc = pc, pa = pa, ssec = ssec, ssea = ssea))

  # test 3, error, redundant arguments
  expect_error(compare_lm(fit1, n = n, pc = pc, pa = pa, ssec = ssec, ssea = ssea))
  expect_error(compare_lm(fit1, fit2, n = n, pc = pc, pa = pa, ssec = ssec, ssea = ssea))

  # test 4, error, model C must has less parameters
  expect_error(compare_lm(fit2, fit1))

  # test 5, error if n < 1
  expect_error(compare_lm(n = 0, pc = pc, pa = pa, ssec = ssec, ssea = ssea))

  # test 6, non-integer n, PC, and PA would be truncated towards zero.
  expect_equal(compare_lm(n = 12.6, pc = 2.6, pa = 4.6, ssec = ssec, ssea = ssea)[2, 1], 12)

  # test 7, error if PC > PA
  expect_error(compare_lm(n = n, pc = 3, pa = 2, ssec = ssec, ssea = ssea))

  # test 7, error if SSEC < SSEA
  expect_error(compare_lm(n = n, pc = pc, pa = pa, ssec = 10, ssea = 9))
})
