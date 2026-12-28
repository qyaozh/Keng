#' Divide a vector into three groups
#'
#' @param x A numeric vector.
#' @param criterion A character value `"1sd"` or a numeric value between 0 and 0.5.
#' @param ordered Logical, determining return an ordered or unordered factor.
#'
#' @details `divide()` divides a vector into three groups using the criterion of 1 SD,
#' or proportions like 0.27. Differing from `cut()`, the medium interval of `divide()`
#' does not include the left and right limits.
#'
#' @returns An ordered or unordered factor with levels Low, Medium, and High.
#' @export
#'
#' @examples x <- 1:100
#' divide(x)
#' divide(x, 0.27)
divide <- function(x, criterion = "1sd", ordered = TRUE) {
  stopifnot(is.numeric(x),
            len1(ordered) && is.logical(ordered) && !is.na(ordered))

  stopifnot(len1(criterion),
            identical(criterion, "1sd") ||
              (is.numeric(criterion) && is.finite(criterion) && criterion > 0 && criterion < 0.5))

  if (criterion == "1sd") {
    ll <- mean(x, na.rm = TRUE) - stats::sd(x, na.rm = TRUE)
    ul <- mean(x, na.rm = TRUE) + stats::sd(x, na.rm = TRUE)
  }
  else if (criterion > 0 && criterion < 0.5) {
    ll <- stats::quantile(x, criterion, na.rm = TRUE)
    ul <- stats::quantile(x, 1 - criterion, na.rm = TRUE)
  }
  xcharacter <- as.character(x[!is.na(x)])
  xcharacter[x <= ll] <- "Low"
  xcharacter[x >= ul] <- "High"
  xcharacter[x > ll & x < ul] <- "Medium"
  factor(xcharacter, levels = c("Low", "Medium", "High"), ordered = ordered)
}
