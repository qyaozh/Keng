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
    all(vapply(list(na.rm, verbose), is_scalar, logical(1))),
    all(vapply(list(na.rm, verbose), is.logical, logical(1)))
  )

  if (verbose && anyNA(x, recursive = TRUE)) {
    if(na.rm == TRUE) message("na.rm = TRUE")
    else message("NA exists, but na.rm = FALSE.")
  }

  base::mean(x, trim = trim, na.rm = na.rm, ...)
}
