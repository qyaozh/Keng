#' Is Numeric Vector Without NAs
#'
#' @param x An R object.
#'
#' @returns logical(1).
#'
#' @details
#' `is_num()` serves checking arguments, for which NA is mostly meaningless,
#' hence `NA` is not allowed.
#'
#' @export
#'
#' @examples is_num(1)
#' is_num(1:5)
#' is_num(c(1:5, NA))

is_num <- function(x) {
  # only accept integer, double, exclude logical, character, complex, raw, factor, Date, POSIXt
  is.numeric(x) &&
    # exclude matrix, array
    is.null(dim(x)) &&
    # exclude Inf, -Inf
    all(is.finite(x)) &&
    length(x) >= 2L
}
