#' A wrapper of base::mean() with na.rm = TRUE
#'
#' @param x See base::mean().
#' @param trim See base::mean().
#' @param na.rm See base::mean().
#' @param verbose Logical, print message of NA or not.
#' @param ... See base::mean().
#'
#' @returns See base::mean().
#' @export
#'
#' @examples mean(c(1, 2, 3, NA))
#' meank(c(1, 2, 3, NA))
meank <- function(x, trim = 0, na.rm = TRUE, verbose = TRUE, ...) {
  stopifnot(
    is.logical(na.rm),
    len1(na.rm),
    !is.na(na.rm),
    is.logical(verbose),
    len1(verbose),
    !is.na(verbose)
  )
  if (verbose) {
    if (any(is.na(x)) && na.rm == TRUE)
      message("na.rm = TRUE")
    else if (any(is.na(x)) && na.rm == FALSE)
      message("NA exists, but na.rm = FALSE.")
  }
  base::mean(x, trim = trim, na.rm = na.rm, ...)
}
