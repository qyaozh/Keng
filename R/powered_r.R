#' Compute r's post-hoc power
#'
#' @param r Pearson's correlation. Cohen (1988) suggested >=0.1, >=0.3, and >=0.5 as cut-off values
#' of Pearson's correlation r for small, medium, and large effect sizes, respectively.
#' @param sig_level Expected significance level. 0 < `sig_level` < 1.
#' @param n The current sample size, should be an integer. `n` could be a vector.
#' Each `n` should be at least 3.
#'
#' @returns `n`, the t_test of `r` at the sample size `n` with `df`, `SE` of `r`,
#' `p` (the p-value of t-test), and the post-hoc power analysis with `delta`
#' (the non-centrality parameter of the t-distribution for the alternative hypothesis),
#' and `power` (the post-hoc power of `r` at the sample size `n`).
#'
#' @references Aberson, C. L. (2019). *Applied power analysis for the behavioral sciences*. Routledge.
#'
#' Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2nd ed.). Routledge.
#'
#' @export
#'
#' @examples powered_r()
powered_r <- function(r = 0.2,
                      n = 200L,
                      sig_level = 0.05) {

  # check arguments
  arguments <- list(r, n, sig_level)

  stopifnot(
    # in power_lm(), n is a vector, here the length of n is not checked
    # and n can not be checked in vapply().
    length(n) >= 1L,
    all(unlist(lapply(list(r, sig_level), len1))),
    all(unlist(lapply(arguments, is.numeric))),
    all(unlist(lapply(arguments, is.finite))),

    r > -1,
    r < 1,
    r != 0,
    sig_level > 0,
    sig_level < 1,
    n >= 3L
  )

  # computation
  df <- n - 2L
  SE <- sqrt((1 - r^2) / df)
  t <- r / SE
  p <- stats::pt(abs(t), df, lower.tail = FALSE) * 2
  d <- 2 * r / sqrt(1 - r^2) #approximate estimate of d
  delta <- d * sqrt(df) / 2
  # right cut-off values of t
  cutoff_right <- stats::qt(1 - sig_level / 2, df)
  power <-
    # power = 1-beta
    1 - ((stats::pt(cutoff_right, df, abs(delta), lower.tail = TRUE) -
            stats::pt(-cutoff_right, df, abs(delta), lower.tail = TRUE)))
  # return
  t_test <- list(
    n = n,
    df = df,
    SE = SE,
    t = t,
    p = p,
    delta = delta,
    power = power
  )
  t_test
}
