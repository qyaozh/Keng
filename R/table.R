#' A wrapper of base::table() with useNA = "ifany"
#'
#' @param ... See base::table().
#' @param exclude See base::table()
#' @param useNA See base::table()
#' @param dnn See base::table()
#' @param deparse.level See base::table()
#'
#' @returns See base::table()
#' @export
#'
#' @examples table(c(1, 2, 1, NA, 5, NA))
#' base::table(c(1, 2, 3, NA, 5, NA))
table <- function(...,
                  exclude = if (useNA == "no")
                    c(NA, NaN),
                  useNA = "ifany",
                  dnn = NULL,
                  deparse.level = 1) {
  dots <- list(...)

  if (any(vapply(dots, function(z) anyNA(z, recursive = TRUE), logical(1))) & useNA != "no") {
    message("useNA != `no`")
  } else if (any(vapply(dots, function(z) anyNA(z, recursive = TRUE), logical(1))) & useNA == "no"){
    message("NA exists, but useNA = 'no'")
  }

  if (missing(dnn)) {
    base::table(...,
                exclude = exclude,
                useNA = useNA,
                deparse.level = deparse.level)
  } else {
    base::table(
      ...,
      exclude = exclude,
      useNA = useNA,
      dnn = dnn,
      deparse.level = deparse.level
    )
  }
}
