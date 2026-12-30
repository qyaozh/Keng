#' Conduct a priori power analysis, and plan the sample size for regression analysis
#'
#' @param pre Proportional Reduction in Error. PRE = The square of partial correlation.
#' In this function, 0 < `pre` < 1.
#' Cohen (1988) suggested >=0.02, >=0.13, and >=0.26 as cut-off values of PRE for small,
#' medium, and large effect sizes, respectively.
#' @param pc Number of parameters of model C (compact model) without focal predictors of interest.
#' Non-integer `pc` is coerced to integer via `as.integer()`.
#' @param pa Number of parameters of model A (augmented model) with focal predictors of interest.
#' Non-integer `pa` is coerced to integer via `as.integer()`.
#' `as.integer(pa)` must be larger than `as.integer(pc)`.
#' @param sig_level Expected significance level for effects of focal predictors.
#' In this function, 0 < `sig_level` < 1.
#' @param power Expected statistical power for effects of focal predictors.
#' In this function, 0 < `power` < 1.
#' @param n_ul The upper limit of the sample size below which the minimum required sample size is searched for.
#' Non-integer `n_ul` is coerced to integer via `as.integer()`.
#' `as.integer(n_ul)` should be at least `as.integer(pa) + 1`. The default is 100000L.
#'
#' @details `n_ul` determines the upper limit of the interval below which power_lm() searches for the minimum required sample size,
#' hence the number of rows of the returned power table `priori` and the right limit of the horizontal axis of the returned power plot.
#' When PRE is very small (e.g., less than 0.001) and power is larger than 0.8,
#' a huge increase in sample size only brings about a trivial increase in power, which is cost-ineffective.
#' To make `power_lm()` omit unnecessary searching, you could set `n_ul` to be a small value.
#'
#' @return A Keng_power class, also a list, is returned:
#' `[[1]]` `PRE`;
#' `[[2]]` `f_squared`, Cohen's f_squared derived from PRE;
#' `[[3]]` `PC`;
#' `[[4]]` `PA`;
#' `[[5]]` `sig_level`, expected significance level for effects of focal predictors;
#' `[[6]]` `power`, expected statistical power for effects of focal predictors;
#' `[[7]]` `n_ul`, the upper limit of sample size;
#' `[[8]]` `root`, the exact decimal `n` found by internal `uniroot()` to reach the expected power;
#' `[[9]]` `minimum`, the minimum sample size required for focal predictors to reach the
#' expected statistical power and significance level;
#' `[[10]]` `priori`, a priori power table with increasing sample sizes (`n_i`), and corresponding
#' `df_A_C`(the df of the numerator of the F-test, i.e., the difference of the dfs between model C and model A),
#' `df_A_i`(the df of the denominator of the F-test, i.e., the df of the model A at the sample size `n_i`),
#' `F_i`(the *F*-test of `PRE` at the sample size `n_i`),
#' `p_i`(the p-value of `F_i`),
#' `lambda_i`(the non-centrality parameter of the F-distribution for the alternative hypothesis, given `PRE` and `n_i`),
#' `power_i`(the actual power of `PRE` at the sample size `n_i`).
#'
#' By default, `print()` prints the primary but not all contents of the `Keng_power` class.
#' To inspect more contents, use `print.AsIs()` or list extracting.
#'
#' @references Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2nd ed.). Routledge.
#'
#' @export
#'
#' @examples power_lm()
#' print(power_lm())
#' plot(power_lm())
power_lm <- function(pre = 0.02,
                     pc = 1L,
                     pa = 2L,
                     sig_level = 0.05,
                     power = 0.8,
                     n_ul = 10000L) {
  arguments <- list(pre, pc, pa, sig_level, power, n_ul)
  stopifnot(
    all(vapply(arguments, is_scalar, logical(1))),
    all(vapply(arguments, is.numeric, logical(1))),

    # If pre = 0, the computation would be endless.
    pre > 0,
    # pre would be subjected to the F-test, hence should be smaller than 1.
    pre < 1,
    # Actually, power could be set be negative.
    power > 0,
    power < 1,
    sig_level > 0,
    # if sig_level = 0, the computation would be endless.
    sig_level < 1
  )

  pc <- as.integer(pc)
  if (is.na(pc))
    stop("`as.integer(pc)` is `NA`.")
  pa <- as.integer(pa)
  if (is.na(pa))
    stop("`as.integer(pa)` is `NA`.")
  n_ul <- as.integer(n_ul)
  if (is.na(n_ul))
    stop("`as.integer(n_ul)` is `NA`.")

  stopifnot(
    pc >= 0,
    pc < pa,
    n_ul >= pa + 1 # uniroot search begin from n_i = pa + 1
  )

  f_squared <- pre / (1 - pre)
  df_A_C <- pa - pc

  # starting gap of current args, n = pa + 1L
  gap <- powered_lm(pre = pre, pc = pc, pa = pa, n = pa + 1L, sig_level = sig_level, check_n = FALSE)$power - power

  # a priori power
  if (gap < 0) {
  root <- tryCatch({
    # code may return error
    stats::uniroot(
      function(n) powered_lm(pre = pre, pc = pc, pa = pa, n = n, sig_level = sig_level, check_n = FALSE)$power - power,
      interval = c(pa + 1L, n_ul)
    )$root
  }, error = function(...) {
    # deal with error
    message(
      paste0("The minimum required sample size does not exist within the range of `pa+1` -", n_ul, "."))
    # minimum <- NA
    return(NA_real_)
  })}
  else root <- pa + 1L

  # minimum sample size
  minimum <- ceiling(root)

  # power plot data
  if (is.na(root)) {
    # root is NA, it's ok to just plot 100 points
    n_i <- seq(pa + 1L, 100L)
  } else {
    n_i <- seq(pa + 1L, minimum)
  }
  priori <- powered_lm(pre = pre, pc = pc, pa = pa, n = n_i, sig_level = sig_level, check_n = FALSE)
  priori <- data.frame(priori)
  names(priori) <- c("n_i", "df_A_C", "df_A_i", "F_i", "p_i", "lambda_i", "power_i")

  method <- "power_lm"

  # return
  structure(
    list(
      PRE = pre,
      f_squared = f_squared,
      PC = pc,
      PA = pa,
      sig_level = sig_level,
      power = power,
      n_ul = n_ul,
      root = root,
      minimum = minimum,
      priori = priori,
      method = method
    ),
    class = c("Keng_power", "list")
  )
}
