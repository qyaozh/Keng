test_that("len1", {
  expect_false(len1(NULL))
  expect_true(len1(NA))
})
