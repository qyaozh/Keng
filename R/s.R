#' Biased Standard Deviation
#'
#' @param x A numeric R object.
#' @param na.rm logical. Should missing values be removed? The default is TRUE.
#'
#' @returns A numeric value. The biased standard deviation of x.
#' @details
#' The biased standard deviation is computed useing the following formula:
#' \deqn{s=\sqrt{\frac{\sum{(x-\hat{x})^2}}{n}}}{sqrt(sum((x-mean(x))^2)/length(x))}
#'
#' @export
#'
#' @examples
#' x <- c(1:10, NA)
#' s(x)
#' s(x, FALSE)
#' # To compare
#' sd(x)
#' sd(x, TRUE)
#' Keng::sdk(x)
s <- function(x, na.rm = TRUE) {
  stopifnot(
    length(x) >= 1L && length(x[!is.na(x)]) >= 1L && is.numeric(x),
    len1(na.rm) && is.logical(na.rm) && !is.na(na.rm))

  if (na.rm) {
    x <- x[!is.na(x)]
    sqrt(sum((x-mean(x))^2)/length(x))
  }
  else sqrt(sum((x-mean(x))^2)/length(x))
}
