test_that("dtukey() returns valid densities", {
  expect_no_error(dtukey(1, 3, 196))
  expect_equal(dtukey(1, 3, 196), 0.416726804278, tolerance = 1e-9)
  expect_length(dtukey(c(1, 2, 3), 3, 196), 3)
  expect_equal(dtukey(c(1, 2), 3, 196), c(dtukey(1, 3, 196), dtukey(2, 3, 196)))
  expect_equal(dtukey(1L, 3, 196), dtukey(1, 3, 196))
  expect_equal(dtukey(0, 3, 196), 0)
  expect_equal(dtukey(-1, 3, 196), 0)
})

test_that("dtukey() rejects invalid q", {
  invalid_q <- list(
    character  = "0.2", matrix = matrix(0.2), array = array(0.2, c(1, 1)),
    data.frame = data.frame(a = 2), logical = TRUE, factor = factor(1),
    complex    = 1 + 2i, na = NA, nan = NaN, inf = Inf,
    empty      = numeric(0), list = list(0.2), na_in_vec = c(0.1, NA)
  )
  for (nm in names(invalid_q)) {
    expect_error(dtukey(invalid_q[[nm]], 3, 30), regexp = "is_scalar_vector", info = nm)
  }
})

test_that("dtukey() checks nmeans, df, and nranges", {
  expect_error(dtukey(1, 1, 30))        # nmeans must be greater than 1
  expect_error(dtukey(1, 3, 1))         # df must be at least 2
  expect_error(dtukey(1, 3, 30, 0))     # nranges must be at least 1
  expect_error(dtukey(1, c(3, 4), 30))  # nmeans must be a scalar
  expect_error(dtukey(1, "3", 30))
  expect_error(dtukey(1, 3, NA))
  expect_error(dtukey(1, 3, 30, NA))
})

test_that("dtukey() integrates to 1", {
  expect_equal(integrate(function(x) dtukey(x, 3, 10), 0, Inf)$value, 1, tolerance = 1e-4)
})
