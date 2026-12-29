#' Is Numeric Vector
#'
#' @param x An R object.
#'
#' @returns logical(1).
#' @export
#'
#' @examples numvec(1)
#' numvec(1:5)
#' numvec(c(1:5, NA))

is_numvec <- function(x) {
  # only accept integer, double, exclude logical, character, complex, raw, factor, Date, POSIXt
  is.numeric(x) &&
    # exclude matrix, array
    is.null(dim(x)) &&
    # exclude Inf, -Inf, accept NA
    all(!is.infinite(x)) &&
    length(x) >= 1L
}
