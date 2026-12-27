#' A wrapper of stats::sd() with na.rm = TRUE
#'
#' @param x See stats::sd().
#' @param na.rm See stats::sd().
#' @param verbose Logical, print message of NA or not.
#' @returns A numeric vector.
#' @export
#'
#' @examples stats::sd(c(1, 1, 1, NA, 1))
#' sdk(c(1, 1, 1, NA, 1))
sdk <- function(x, na.rm = TRUE, verbose = TRUE) {
  stopifnot(
    is.logical(na.rm),
    length(na.rm) == 1L,
    !is.na(na.rm),
    is.logical(verbose),
    length(verbose) == 1L,
    !is.na(verbose)
  )
  if (verbose) {
    if (any(is.na(x)) && na.rm == TRUE)
      message("na.rm = TRUE")
    else if (any(is.na(x)) && na.rm == FALSE)
      message("NA exists, but na.rm = FALSE.")
  }
  stats::sd(x, na.rm = na.rm)
}
