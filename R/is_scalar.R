#' Is Scalar
#'
#' @param x An R object.
#'
#' @returns logical(1).
#'
#' @export
#'
#' @examples is_scalar(1:5)
#' is_scalar(1)
#' is_scalar("1")
#' is_scalar(TRUE)

is_scalar <- function(x) {
  # exclude list, data.frame, environment, Date, POSIXt
  is.atomic(x) &&
    # exclude object that has has a class attribute, like factor, Date, POSIXt, difftime, units
    !is.object(x) &&
    # exclude matrix, array
    is.null(dim(x)) &&
    # length 1, the length of NULL is 0.
    length(x) == 1L &&
    !is.na(x) &&
    # exclude Inf, -Inf
    !is.infinite(x)
}
