#' Evaluate whether the length of x is 1
#'
#' @param x an R object.
#'
#' @returns Logical(1).
#' @export
#'
#' @examples len1(NA)
#' len1(NULL)
len1 <- function(x){
  if (missing(x)) stop("x is missing.")
  length(x) == 1L
}
