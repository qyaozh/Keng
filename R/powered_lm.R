#' Compute lm's post-hoc power
#'
#' @param pre Proportional Reduction in Error.
#' PRE = The square of partial correlation.
#' Cohen (1988) suggested >=0.02, >=0.13, and >=0.26 as cut-off values of PRE for small,
#' medium, and large effect sizes, respectively.
#' @param pc Number of parameters of model C (compact model) without focal predictors of interest.
#' Non-integer `pc` is coerced to integer via `as.integer()`.
#' @param pa Number of parameters of model A (augmented model) with focal predictors of interest.
#' Non-integer `pa` is coerced to integer via `as.integer()`.
#' `as.integer(pa)` should be larger than `as.integer(pc)`.
#' @param n The current sample size, should be an integer. `n` could be a vector.
#' Each `n` should be at least `pa + 1L`.
#' @param sig_level Expected significance level for effects of focal predictors.  0 < `sig_level` < 1.
#' @param check_n logical(1). Check or not check whether n's value is integer.
#'
#' @returns `n`, the F_test of `PRE` at the sample size `n` with
#' `df_A_C`,
#' `df_A` (the df of the model A at the sample size `n`),
#' `F` (the F-test of `PRE` at the sample size `n`),
#' `p` (the p-value of F-test at the sample size `n`), and the post-hoc power analysis with
#' `lambda` (the non-centrality parameter of `F` at the sample size `n`),
#' and `power` (the post-hoc power at the sample size `n`).

#' @export
#'
#' @examples powered_lm()
powered_lm <- function(pre = 0.04,
         pc = 1L,
         pa = 2L,
         n = 200L,
         sig_level = 0.05,
         check_n = TRUE) {

  stopifnot(
    all(vapply(list(pre, pc, pa, sig_level), is_scalar, logical(1))),
    all(vapply(list(pre, pc, pa, sig_level), is.numeric, logical(1))),
    is_scalar_vector(n),
    is_scalar(check_n) && is.logical(check_n),

    # valid range
    # If pre = 0, the computation would be endless.
    # pre would be subjected to the F-test, hence should be smaller than 1.
    pre > 0 && pre < 1,

    # if sig_level = 0, the computation would be endless.
    sig_level > 0 && sig_level < 1
  )

  if (pc > .Machine$integer.max)
    stop("pc > .Machine$integer.max")
  else pc <- as.integer(pc)

  if (pa > .Machine$integer.max)
    stop("pa > .Machine$integer.max")
  else pa <- as.integer(pa)

  stopifnot(
    pc >= 0,
    pc < pa,
    # `n` should be at least `pa + 1L`
    n >= pa + 1L
  )

  # check n, but not coerce
  if (check_n && (n != floor(n)))
    warning("n's value should be integer.")

  f_squared <- pre / (1 - pre)
  df_a_c <- pa - pc

  # post-hoc power
  df_a <- n - pa
  f <- (pre / df_a_c) / ((1 - pre) / df_a)
  p <- stats::pf(f, df_a_c , df_a, lower.tail = FALSE)
  lambda <- f_squared * df_a
  power <- stats::pf(stats::qf((1 - sig_level), df_a_c , df_a),
                          df_a_c,
                          df_a,
                          lambda,
                          lower.tail = FALSE)
  # return F_test
  list(
    n = n,
    df_A_C = df_a_c,
    df_A = df_a,
    F = f,
    p = p,
    lambda = lambda,
    power = power
  )
}
