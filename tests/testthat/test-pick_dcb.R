test_that("pick_dcb", {
  expect_equal(length(pick_dcb(10, verbose = FALSE)[[1]]), 2)
  expect_equal(length(pick_dcb(10, verbose = FALSE)[[1]][[1]]), 6)
  expect_equal(length(pick_dcb(10, verbose = FALSE)[[1]][[2]]), 1)
})
