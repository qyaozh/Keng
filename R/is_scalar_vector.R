#' Is Numeric Scalar or Vector without NAs
#'
#' @param x An R object.
#'
#' @returns logical(1).
#'
#' @export
#'
#' @examples is_scalar_vector(1)
#' is_scalar_vector(c(1, NA))
#' is_scalar_vector(1:5)
#' is_scalar_vector(c(1:5, NA))
is_scalar_vector <- function(x) {
  # only accept integer, double, exclude logical, character, complex, raw, factor, Date, POSIXt
  is.numeric(x) &&
    # exclude matrix, array
    is.null(dim(x)) &&
    # exclude Inf, -Inf
    all(is.finite(x)) &&
    length(x[!is.na(x)]) >= 1L
}
