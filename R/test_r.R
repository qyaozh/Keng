#' Test the significance and analyze the power for r
#'
#' @param r Pearson's correlation. Cohen (1988) suggested >=0.1, >=0.3, and >=0.5 as cut-off values
#' of Pearson's correlation r for small, medium, and large effect sizes, respectively.
#' @param sig_level Expected significance level. 0 < `sig_level` < 1.
#' @param n Sample size of r. Non-integer `n` is coerced to integer via `as.integer()`.
#' `n` should be at least 4.
#'
#' @details To test the significance of the r using the one-sample t-test,
#' the SE of `r` is determined by the following formula:
#' \deqn{SE = \sqrt{\frac{1 - r^2}{n - 2}}}{SE = sqrt((1 - r^2)/(n - 2))}
#' Another way is transforming `r` to Fisher's z using the following formula:
#' \deqn{fz = \operatorname{atanh}(r)}{fz = atanh(r)}
#' with the SE of `fz` being
#' \deqn{\frac{1}{\sqrt{n - 3}}}{SE_fz = 1/sqrt(n - 3)}
#' Fisher's z is commonly used to compare two Pearson's correlations from independent samples.
#' Fisher's transformation is presented here only to satisfy the curiosity of users who are
#' interested in the difference between t-test and Fisher's transformation.
#'
#' The post-hoc power of `r`'s t-test is computed through the way of Aberson (2019).
#' Other software and R packages like SPSS and `pwr` give different power estimates due to
#' underlying different formulas. `Keng` adopts Aberson's approach because this approach guarantees
#' the equivalence of r and PRE.
#'
#' @return A list with the following results:
#' `[[1]]` `r`, the given r;
#' `[[2]]` `d`, Cohen's d derived from `r`; Cohen (1988) suggested >=0.2, >=0.5, and >=0.8
#' as cut-off values of `d` for small, medium, and large effect sizes, respectively.
#' `[[3]]` Integer `n`;
#' `[[4]]` t-test of `r` (incl., `r`, `df` of r, `SE_r`, `t`, `p_r`),
#' CI of `r` at level `1 - sig_level` based on t-test (`LLCI_r_t`, `ULCI_r_t`),
#' and post-hoc power of `r` (incl., `delta_post`, `power_post`);
#' `[[5]]` Fisher's z transformation (incl., `fz` of `r`, z-test of `fz` \[`SE_fz`, `z`, `p_fz`\]),
#' and CI (`LLCI_r_fz`, `ULCI_r_fz`)  of `r` at level `1 - sig_level` derived from `fz`.
#'
#' Note that the returned CI of `r` may be out of r's valid range \[-1, 1\].
#' This "error" is deliberately left to users, who should correct the CI manually in reports.
#'
#' @references Aberson, C. L. (2019). *Applied power analysis for the behavioral sciences*. Routledge.
#'
#' Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2nd ed.). Routledge.
#'
#' @export
#'
#' @examples test_r(0.2, 193)
#'
#' # compare the p-values of t-test and Fisher's transformation
#' for (i in seq(30, 200, 10)) {
#' cat(c("n = ", i, ", difference between ps = ",
#'        format(
#'         abs(test_r(0.2, i)[["t_test"]]["p_r"] - test_r(0.2, i)[["Fisher_z"]]["p_fz"]),
#'         nsmall = 12,
#'         scientific = FALSE)),
#'       sep = "",
#'       fill = TRUE)
#' }

test_r <- function(r = NULL,
                   n = NULL,
                   sig_level = 0.05){

  stopifnot(length(r) == 1L,
            is.numeric(r),
            is.finite(r),
            abs(r) < 1,
            r != 0,

            length(n) == 1L,
            is.numeric(n),
            is.finite(n),
            n >= 4,
            length(sig_level) == 1L,

            is.numeric(sig_level),
            is.finite(sig_level),
            sig_level > 0,
            sig_level < 1)

  n <- as.integer(n)

  d <- 2 * r / sqrt(1 - r ^ 2) # approximate estimate of d

  # t-test of r
  df <- n - 2
  SE_r <- sqrt((1 - r ^ 2) / df)
  t <- r / SE_r
  p_r <- stats::pt(abs(t), df, lower.tail = FALSE) * 2
  CI_t_half <- stats::qt(p = 1 - sig_level / 2, df = df) * SE_r
  LLCI_r_t <- r - CI_t_half
  ULCI_r_t <- r + CI_t_half

  # power of r based on delta
  delta_post <- d * sqrt(df) / 2
  # right cut-off values of t
  cutoff_right <- stats::qt(1 - sig_level / 2, df)
  power_post <-
    # power = 1-beta
    1 - ((stats::pt(cutoff_right, df, abs(delta_post), lower.tail = TRUE) -
    stats::pt(-cutoff_right, df, abs(delta_post), lower.tail = TRUE)))

  # CI_z, CI based on Fisher's z
  fz <- atanh(r) # Adjustment is not used
  SE_fz <- 1 / sqrt(n - 3)
  z <- fz / SE_fz
  p_fz <- stats::pnorm(abs(z), lower.tail = FALSE) * 2
  CI_z_half <- stats::qnorm(1 - sig_level / 2) * SE_fz
  LLCI_r_fz <- tanh(fz - CI_z_half)
  ULCI_r_fz <- tanh(fz + CI_z_half)

list(
  r = r,
  d = d,
  n = n,
  t_test = c(
    r = r,
    df = df,
    SE_r = SE_r,
    t = t,
    p_r = p_r,
    LLCI_r_t = LLCI_r_t,
    ULCI_r_t = ULCI_r_t,
    delta_post = delta_post,
    power_post = power_post
  ),
  Fisher_z = c(
    fz = fz,
    SE_fz = SE_fz,
    z = z,
    p_fz = p_fz,
    LLCI_r_fz = LLCI_r_fz,
    ULCI_r_fz = ULCI_r_fz
  )
)
}
