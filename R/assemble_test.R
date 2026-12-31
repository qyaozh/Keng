#' Assemble Two Tests from Question Bank
#'
#' @param banksize A numeric vector of question bank sizes, with one value per question type.
#' `banksize` is coerced to integer via `as.integer()`.
#' @param testsize A numeric vector of question sizes in one test, with one value per question type.
#' `testsize` is coerced to integer via `as.integer()`.
#' @param point A numeric vector of points for a single question, with one value per question type.
#' "point" could be NULL.
#'
#' @returns A list of two tests. Each test contains questions randomly sampled
#' from question banks. Questions are named after their types and numbers.
#'
#' @export
#'
#' @examples # assemble test A and test B
#' banksize <- c(100L, 100L, 100L, 100L)
#' testsize <- c(40L, 10L, 4L, 2L)
#' point <- c(1, 2, 5, 10)
#' ab <- assemble_test(banksize, testsize, point)
#' # compute the question overlap rate of two tests
#' length(intersect(unlist(ab[[1]]), unlist(ab[[2]])))/sum(testsize)

assemble_test <- function(banksize = c(100L, 100L, 100L, 100L),
                          testsize = c(40L, 10L, 4L, 2L),
                          point = NULL) {

  stopifnot(is_num(banksize),
            is_num(testsize),
            length(banksize) == length(testsize))

  if (any(banksize > .Machine$integer.max))
    stop("banksize > .Machine$integer.max")
  else banksize <- as.integer(banksize)

  if (any(testsize > .Machine$integer.max))
    stop("testsize > .Machine$integer.max")
  else testsize <- as.integer(testsize)

  stopifnot(all(banksize > 0L),
            all(testsize > 0L),
            all(testsize < banksize))

  if (!is.null(point)) {
    stopifnot(is_num(point), length(testsize) == length(point))
    message(sprintf("Test total points: %s.", format(sum(testsize * point), scientific = FALSE)))
  }

  tests <- list()
  for (i in 1:2) {
    test <- list()
    for (j in seq_along(banksize)) {
      test[[j]] <- sample.int(banksize[j], testsize[j])
      test[[j]] <- paste0("Type", j, "_", test[[j]])
    }
    tests[[i]] <- test
  }
  return(tests)
}
