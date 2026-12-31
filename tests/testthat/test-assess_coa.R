test_that("assess_coa", {
  set.seed(20250902)
  dat <- data.frame(
    session1 = 60 + sample.int(40, 100, 1),
    session2 = 60 + sample.int(40, 100, 1),
    session3 = 60 + sample.int(40, 100, 1)
  )
  sw    <- c(0.2, 0.3, 0.5)
  point <- c(100, 100, 100)
  ow1 <- c(0.1, 0.4, 0.5)
  ow2 <- c(0.2, 0.2, 0.6)
  ow3 <- c(0.3, 0, 0.7)

  coa <- assess_coa(dat, sw, point, ow1, ow2, ow3)
  expect_true(is.data.frame(coa))
  expect_true(is.list(attr(coa, "weights")))
})
