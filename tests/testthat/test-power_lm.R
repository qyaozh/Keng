test_that("power_lm", {
  # test 1
  out1 <- unlist(powered_lm(PRE = calc_pre(r_p = 0.2)$PRE, PC = 1, PA = 2, n = 193))
  out2 <- power_lm(PRE = calc_pre(r_p = 0.2)$PRE, PC = 1, PA = 2)
  out2 <- unlist(out2$priori[nrow(out2$priori),])
  expect_equal(out1, out2, ignore_attr = TRUE)

  # test 2, power_lm, compare_lm
  data("well1")
  fit1 <- lm(flourish ~ csss + cssr + cssf + csst, well1)
  fit2 <- lm(flourish ~ csss + cssr + cssf + csst + cssp, well1)
  expect_equal(
    powered_lm(PRE = compare_lm(fit1, fit2)[8, 4], PC = 5, PA = 6, n = nrow(well1))$F,
    compare_lm(fit1, fit2)[9, 4],
    ignore_attr = TRUE)

  # test 3, error if PRE <= 0
  expect_error(power_lm(0))
  expect_error(power_lm(-0.1))

  # test 4, error if PC > PA
  expect_error(power_lm(PC = 2, PA = 1))

  # test 5, error, power and power.ul
  expect_error(power_lm(power = -0.1))
  expect_error(power_lm(power = 1.1)) # power.ul >= power is not TRUE

  # test 6, error of PRE
  expect_error(power_lm(PRE = 0))
  expect_error(power_lm(PRE = 1))

  # test 6, error of n_ul
  expect_error(power_lm(PC = 0, PA = 1, n_ul = -1))
  expect_error(power_lm(PC = 0, PA = 1, n_ul = 0))
  expect_error(power_lm(PC = 0, PA = 1, n_ul = 1))
})
