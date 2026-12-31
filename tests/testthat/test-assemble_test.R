test_that("assemble_test", {
  expect_message(
    assemble_test(
      banksize = c(100, 100, 100, 100),
      testsize = c(40, 10, 4, 2),
      point = c(1, 2, 5, 10)))
  expect_no_error(
    assemble_test(
      banksize = c(100, 100, 100, 100),
      testsize = c(40, 10, 4, 2)))
  expect_error(
    assemble_test(
      banksize = c(0, 100, 100, 100),
      testsize = c(40, 10, 4, 2)))
  expect_error(
    assemble_test(
      banksize = c(100, 100, 100, 100),
      testsize = c(0, 10, 4, 2)))
  expect_error(
    assemble_test(
      banksize = c(100, 100, 100, 100),
      testsize = c(400, 10, 4, 2)))
})
