#' Cut-off values of Pearson's correlation r with known sample size n
#'
#' @param n Sample size of Pearson's correlation r. n could be a vector.
#' Non-integer n is coerced via as.integer().
#' All elements of n should be at least 3.
#'
#' @return A data.frame including the cut-off values of r at the significance levels of p = 0.1, 0.05, 0.01, 0.001.
#' r with the absolute value larger than the cut-off value is significant at the corresponding significance level.
#'
#' @details
#' Given n and p, t and then r could be determined. The formula used could be found in `test_r()`'s documentation.
#'
#' @export
#'
#' @examples cut_r(193)
cut_r <- function(n) {
  stopifnot(
    (is_scalar(n) && is.numeric(n)) || is_num(n))
  n <- as.integer(n)
  stopifnot(
    all(!is.na(n)),
    all(n >= 3))
  p <- c(0.1, 0.05, 0.01, 0.001)

  df_np <- expand.grid(p = p, n = n, KEEP.OUT.ATTRS = FALSE)
  t <- stats::qt(1 - df_np$p/2, df = df_np$n - 2)
  data.frame(n = df_np$n, p = df_np$p,
             r = t / sqrt(t^2 + (df_np$n - 2)))
}
