test_that("power_lm", {
  # test 1
  out1 <- unlist(powered_lm(pre = calc_pre(r_p = 0.2)$PRE, pc = 1, pa = 2, n = 193))
  out2 <- power_lm(pre = calc_pre(r_p = 0.2)$PRE, pc = 1, pa = 2)
  out2 <- unlist(out2$priori[nrow(out2$priori),])
  expect_equal(out1, out2, ignore_attr = TRUE)

  # test 2, power_lm, compare_lm
  data("well1")
  fit1 <- lm(flourish ~ csss + cssr + cssf + csst, well1)
  fit2 <- lm(flourish ~ csss + cssr + cssf + csst + cssp, well1)
  expect_equal(
    powered_lm(pre = compare_lm(fit1, fit2)[8, 4], pc = 5, pa = 6, n = nrow(well1))$F,
    compare_lm(fit1, fit2)[9, 4],
    ignore_attr = TRUE)

  # test 3, error if PRE <= 0
  expect_error(power_lm(0))
  expect_error(power_lm(-0.1))

  # test 4, error if pc > pa
  expect_error(power_lm(pc = 2, pa = 1))

  # test 5, error, power
  expect_error(power_lm(power = -0.1))
  expect_error(power_lm(power = 1.1))

  # test 6, error of PRE
  expect_error(power_lm(pre = 0))
  expect_error(power_lm(pre = 1))

  # test 6, error of n_ul
  expect_error(power_lm(pc = 0, pa = 1, n_ul = -1))
  expect_error(power_lm(pc = 0, pa = 1, n_ul = 0))
  expect_error(power_lm(pc = 0, pa = 1, n_ul = 1))
})
