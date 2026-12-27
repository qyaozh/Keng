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
         sig_level = 0.05) {

  stopifnot(
    length(pre) == 1L,
    length(pc) == 1L,
    length(pa) == 1L,
    length(sig_level) == 1L,

    is.numeric(pre),
    is.numeric(pc),
    is.numeric(pa),
    is.numeric(n),
    is.numeric(sig_level),

    is.finite(pre),
    is.finite(pc),
    is.finite(pa),
    is.finite(n),
    is.finite(sig_level),

    # valid range
    # If pre = 0, the computation would be endless.
    pre > 0,
    # pre would be subjected to the F-test, hence should be smaller than 1.
    pre < 1,
    # if sig_level = 0, the computation would be endless.
    sig_level > 0,
    sig_level < 1
  )

  pc <- as.integer(pc)
  pa <- as.integer(pa)

  stopifnot(
    pc >= 0,
    pc < pa,
    # `n` should be at least `pa + 1L`
    n >= pa + 1L,

    sum(sapply(list(
      pre, pc, pa, n, sig_level
    ), is.null)) == 0
  )

  f_squared <- pre / (1 - pre)
  df_A_C <- pa - pc

  # post-hoc power
  df_A <- n - pa
  F <- (pre / df_A_C) / ((1 - pre) / df_A)
  p <- stats::pf(F, df_A_C , df_A, lower.tail = FALSE)
  lambda <- f_squared * df_A
  power <- stats::pf(stats::qf((1 - sig_level), df_A_C , df_A),
                          df_A_C,
                          df_A,
                          lambda,
                          lower.tail = FALSE)
  F_test <- list(
    n = n,
    df_A_C = df_A_C,
    df_A = df_A,
    F = F,
    p = p,
    lambda = lambda,
    power = power
  )
  F_test
}
