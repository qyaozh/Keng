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
#' @returns An ordered or unordered factor with levels low, medium, and high.
#' @export
#'
#' @examples divide(1:100)
#' divide(1:100, 0.27)
#' divide(c(1:100, NA, 20:89))
divide <- function(x, criterion = "1sd", ordered = TRUE) {
  stopifnot(is.numeric(x),
            is.null(dim(x)),
            length(x) > 2,
            all(is.finite(x[!is.na(x)])),
            len1(ordered),
            is.logical(ordered),
            !is.na(ordered),
            len1(criterion)
            )

  if(!identical(criterion, "1sd"))
    stopifnot(is.numeric(criterion),
              is.finite(criterion),
              criterion > 0,
              criterion < 0.5)

  # x must not be a constant
  xsd <- stats::sd(x, na.rm = TRUE)
  stopifnot(xsd > 0)

  if (criterion == "1sd") {
    xmean <- mean(x, na.rm = TRUE)
    ll <- xmean - xsd
    ul <- xmean + xsd
  }
  else {
    ll <- stats::quantile(x, criterion, na.rm = TRUE)
    ul <- stats::quantile(x, 1 - criterion, na.rm = TRUE)
  }

  stopifnot(ll < ul)

  xcharacter <- rep(NA_character_, length(x))
  notna  <- !is.na(x)
  xcharacter[notna & x <= ll] <- "low"
  xcharacter[notna & x >= ul] <- "high"
  xcharacter[notna & x > ll & x < ul] <- "medium"

  factor(xcharacter, levels = c("low", "medium", "high"), ordered = ordered)
}
