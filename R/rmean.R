#' A wrapper of base::rowMeans() with na.rm = TRUE
#'
#' @param x See base::rowMeans().
#' @param na.rm See base::rowMeans().
#' @param dims See base::rowMeans().
#' @param verbose Logical, print message of NA or not.
#'
#' @returns See base::rowMeans().
#' @export
#'
#' @examples dat <- data.frame(
#' x = 1:6,
#' y = c(1, 2, 1, NA, 5, NA))
#' rowMeans(dat)
#' rmean(dat)
rmean <- function(x, na.rm = TRUE, dims = 1, verbose = TRUE) {
  arguments <- list(na.rm, verbose)

  stopifnot(
    all(vapply(arguments, is.logical, logical(1))),
    all(vapply(arguments, len1, logical(1))),
    all(!vapply(arguments, is.na, logical(1)))
  )

  if (verbose) {
    if (anyNA(x, recursive = TRUE) && na.rm == TRUE) {
      message("na.rm = TRUE")
    } else if (anyNA(x, recursive = TRUE) && na.rm == FALSE)
      message("NA exists, but na.rm = FALSE.")
  }

  base::rowMeans(x, na.rm = na.rm, dims = dims)
}
