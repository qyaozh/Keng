#' A wrapper of base::mean() with na.rm = TRUE
#'
#' @param x See base::mean().
#' @param trim See base::mean().
#' @param na.rm See base::mean().
#' @param ... See base::mean().
#'
#' @returns See base::mean().
#' @export
#'
#' @examples base::mean(c(1, 2, 3, NA))
#' mean(c(1, 2, 3, NA))
mean <- function(x, trim = 0, na.rm = TRUE, ...) {
  if (any(is.na(x)) & na.rm == TRUE)
    message("na.rm = TRUE")
  else if (any(is.na(x)) & na.rm == FALSE)
    message("NA exists, but na.rm = FALSE.")

  base::mean(x, trim = trim, na.rm = na.rm, ...)
}
