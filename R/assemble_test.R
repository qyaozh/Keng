#' Assemble Two Tests from Question Bank
#'
#' @param banksize A numeric vector, of which each element indicate
#' the bank size of each question type.
#' `banksize` is coerced to integer via `as.integer()`.
#' @param testsize A numeric vector, of which each element indicate
#' the test size of each question type in one test.
#' `testsize` is coerced to integer via `as.integer()`.
#'
#' @returns A list of two tests. Each test contains questions randomly sampled
#' from question banks. Questions are named after their types and numbers.
#' @export
#'
#' @examples # assemble test A and test B
#' ab <- assemble_test()
#' # compute the question overlap rate of two sampled tests
#' overlap <- length(intersect(unlist(ab[[1]]), unlist(ab[[2]])))/sum(c(40, 10, 4, 2))
#' cat(paste0("The overlap rate of questions in two tests is ", overlap))

assemble_test <- function(banksize = c(100, 100, 100, 100),
                          testsize = c(40, 10, 4, 2)) {
  stopifnot(is_num(banksize),
            is_num(testsize),
            length(banksize) == length(testsize))

  banksize <- as.integer(banksize)
  if(anyNA(banksize)) stop("`as.integer(banksize)` is `NA`.")
  testsize <- as.integer(testsize)
  if(anyNA(testsize)) stop("`as.integer(testsize)` is `NA`.")

  stopifnot(all(banksize > 0L),
            all(testsize > 0L),
            all(testsize < banksize))

  tests <- list()
  for (i in 1:2) {
    test <- list()
    for (j in seq_along(banksize)) {
      test[[j]] <- sample.int(banksize[j], testsize[j])
      test[[j]] <- paste("type", j, test[[j]], sep = "_")
    }
    tests[[i]] <- test
  }
  return(tests)
}
