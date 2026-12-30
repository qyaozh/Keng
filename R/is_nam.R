#' Is Numeric Vector with NAs
#'
#' @param x An R object.
#'
#' @returns logical(1).
#'
#' @details
#' `is_nam()` accepts numeric vectors with NAs, and the length must be at least 2.
#'
#' @export
#'
#' @examples is_nam(1)
#' is_nam(1:5)
#' is_nam(c(1:5, NA))

is_nam <- function(x) {
  # only accept integer, double, exclude logical, character, complex, raw, factor, Date, POSIXt
  is.numeric(x) &&
    # exclude matrix, array
    is.null(dim(x)) &&
    # exclude Inf, -Inf
    all(!is.infinite(x)) &&
    length(x) >= 2L
}
