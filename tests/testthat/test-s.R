test_that("s", {
  expect_lt(s(1:10), sd(1:10))
  expect_error(s(c(1:10, NA, Inf)))
  expect_error(s(matrix(c(1:10, NA, 2), 2)))
  expect_error(s(data.frame(c(1:10, NA, 2), 2)))
  expect_error(s(list(c(1:10, NA, 2), 2)))
})
