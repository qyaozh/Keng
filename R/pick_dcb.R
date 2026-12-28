#' Pick Double Color Balls
#'
#' @param size The size of sets of double color balls to pick.
#' Non-integer `size` is coerced to integer via `as.integer()`.
#' @param verbose A logical value. Print the numbers picked or not.
#'
#' @returns Print the numbers picked, and return the invisible `balls` list that stored these numbers.
#' @export
#'
#' @examples pick_dcb(10)
#' out <- pick_dcb(10, verbose = FALSE)
#' out
pick_dcb <- function(size = 1L, verbose = TRUE) {

  stopifnot(
    len1(size),
    is.numeric(size),
    is.finite(size),
    size >= 1L,

    len1(verbose),
    is.logical(verbose),
    !is.na(verbose)
  )

  size <- as.integer(size)

  # recover seed when exit
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  } else {
    on.exit(rm(".Random.seed", envir = globalenv()), add = TRUE)
  }
  # make sampling not reproducible
  set.seed(NULL)
  balls <- list()
  for (i in 1:size) {
    balls[[i]] <- list(red = sort(sample.int(33, 6)),
                    blue = sort(sample.int(16, 1)))
    if (verbose)
      cat(
        paste(balls[[i]]$red, collapse = ", "),
        "&",
        balls[[i]]$blue,
        "\n"
      )
  }
  invisible(balls)
}
