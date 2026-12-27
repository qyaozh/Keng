#' Scale a vector
#'
#' @param x The original vector.
#' @param m The expected Mean of the scaled vector.
#' @param sd The expected Standard Deviation (unit) of the scaled vector.
#'
#' @return The scaled vector.
#'
#' @details
#' To scale `x`, its mean, or standard deviation (unit), or both, could be changed.
#' Raw means and sds are computed internally, for which the missing values of `x` are removed if any.
#'
#' If `m` = 0 (default), and `sd` = `NULL`(default), `x` would be mean-centered (default).
#'
#' If `m` = `NULL`, the mean of `x` would not change.
#' If `m` is not `NULL`, the mean of `x` would be transformed to `m`.
#'
#' If `m` = `NULL` or 0, and `sd` = 1, `x` would be standardized to be its z-score with m = 0 and sd = 1.
#' The mean and standardized score are not necessarily 0 and 1.
#'
#' @export
#'
#' @examples
#' (x <- rnorm(10, 5, 2))
#' # Mean-center x.
#' scalek(x)
#' scalek(x, m = 0)
#' # Transform the mean of x to 3.
#' scalek(x, m = 3)
#' # Transform x to its z-score.
#' scalek(x, sd = 1)
#' # Standardize x with m = 100 and sd = 15.
#' scalek(x, m = 100, sd = 15)

scalek <- function(x, m = 0, sd = NULL) {
  stopifnot(
    is.numeric(x),
    is.vector(x),
    is.null(m) || (length(m) == 1L && is.numeric(m) && is.finite(m)),
    is.null(sd) || (length(sd) == 1L && is.numeric(sd) && is.finite(sd) && sd > 0)
  )

  x_mean <- mean(x, na.rm = TRUE)
  x_sd <- stats::sd(x, na.rm = TRUE)

  if (!is.finite(x_mean) || !is.finite(x_sd) || x_sd <= 0)
    stop("`x` must have a finite mean and a positive standard deviation after removing NAs.")

  if (is.null(m)) m <- x_mean
  if (is.null(sd)) sd <- x_sd

  m + (x - x_mean) / x_sd * sd
}

