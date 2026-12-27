#' Pick Super Lotto numbers
#'
#' @param size An integer. The size of sets of Super Lotto numbers to pick.
#' Non-integer `size` is coerced to integer via `as.integer()`.
#' @param verbose A logical value. Print the numbers picked or not.
#'
#' @returns Print the numbers picked, and return the invisible `balls` list that stored these numbers.
#' @export
#'
#' @examples # Example 1
#' pick_sl(10)
#' # Example 2
#' out <- pick_sl(10, verbose = FALSE)
#' out
#' # Example 3
#' # create an empty list
#' balls <- list(c(front = rep(NA, 5),
#'                 back = rep(NA, 2))
#' )
#  # specify the lucky numbers
#' luck <- list(c(front = c(10L, 13L, 14L, 19L, 27L),
#'                back = c(6L, 10L)))
#' # limit the max number of draws
#' times <- 9999
#' # try
#' # count the number of draws
#' i <- 0
#' balls <- list(c(front = integer(5),
#'                back = integer(2)))
#' while (!identical(balls, luck) && i < times) {
#'   i <- i + 1
#'   balls = pick_sl(verbose = FALSE)
#'   if (identical(balls, luck)) {
#'     print(i)
#'     print(balls)
#'   }
#'   else
#'     if (i == times) {
#'       cat(i, "failed to draw the lucky numbers\n")
#'       break}
#' }
pick_sl <- function(size = 1L, verbose = TRUE) {

  stopifnot(
    length(size) == 1L,
    is.numeric(size),
    is.finite(size),

    length(verbose) == 1L,
    is.logical(verbose),
    !is.na(verbose)
  )

  size <- as.integer(size)

  stopifnot(size >= 1L)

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
    balls[[i]] <- c(front = sort(sample.int(35, 5)),
                    back = sort(sample.int(12, 2)))
    if (verbose)
      cat(
        paste(balls[[i]][1:5], collapse = ", "),
        "&",
        paste(balls[[i]][6:7], collapse = ", "),
        "\n"
      )
  }
  invisible(balls)
}

