#' A wrapper of base::rowMeans() with na.rm = TRUE
#'
#' @param x See base::rowMeans().
#' @param na.rm See base::rowMeans().
#' @param dims See base::rowMeans().
#'
#' @returns See base::rowMeans().
#' @export
#'
#' @examples dat <- data.frame(
#' x = 1:6,
#' y = c(1, 2, 1, NA, 5, NA))
#' base::rowMeans(dat)
#' rowMeans(dat)
rowMeans <- function(x, na.rm = TRUE, dims = 1) {
  if (anyNA(x, recursive = TRUE) & na.rm == TRUE) {
    message("na.rm = TRUE")
  } else if (anyNA(x, recursive = TRUE) & na.rm == FALSE)
    message("NA exists, but na.rm = FALSE.")
  base::rowMeans(x, na.rm = na.rm, dims = dims)
}
