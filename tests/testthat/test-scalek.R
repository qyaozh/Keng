test_that("scalek", {
  x <- rnorm(10)
  expect_equal(scalek(x), (x - mean(x))) # mean-centering
  expect_equal(scalek(x, sd = 1), (x - mean(x))/sd(x)) # z-score
  expect_equal(scalek(x), as.vector(scalek(x, scalek = FALSE))) # mean-centering
  expect_equal(scalek(x, sd = 1), as.vector(scalek(x))) # z-score
  expect_equal(mean(scalek(x, m = 100, sd = 15)), 100) # M of standardized score
  expect_equal(sd(scalek(x, m = 100, sd = 15)), 15) # SD of standardized score
  expect_equal(scalek(x), scalek(x, m = 0))

  # test NA
  expect_error(scalek(NA))
  expect_equal(scalek(c(x, NA)), c(scalek(x), NA))
})
