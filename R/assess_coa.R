
#' Assess course objective achievement
#'
#' @param data A wide-format data.frame that only contains student's grades of each session.
#' `assess_coa` assumes the highest score for each session and the final grade is 100,
#' given that weights are assigned by users.
#' @param sw A vector that weights sessions for the final grade.
#' The length of `sw` is the number of sessions. Typically,
#' the final grade is based on the regular grade and final exam grade,
#' in which condition the length of `sw` is 2. The range of each weight should be 0-1.
#' The sum of `sw` should be 1.
#' @param ow1 A vector that weights course objectives for session 1.
#' The length of `ow1` is the number of course objectives.
#' The range of each weight should be 0-1. The sum of `ow1` should be 1.
#' @param ... ow2, ow3, ...
#' Other vectors that weight course objectives for session2, session3, ...
#' The number of ow* arguments should be equal to the length of `sw`.
#'
#' @returns A data.frame containing grades of each session, final grades, and achievements of each
#' objective. This data.frame also has an attribute named "weights" that contains a list of
#' session_weights, objective_weights_by_session, and objective_weights_weighted_by_session
#' @export
#'
#' @examples data <- data.frame(
#'   session1 = 60 + sample.int(40, 100, 1),
#'   session2 = 60 + sample.int(40, 100, 1)
#' )
#' session_weights    <- c(0.4, 0.6)
#' ow1 <- c(0.1, 0.4, 0.5)
#' ow2 <- c(0.2, 0.2, 0.6)
#' coa <- assess_coa(
#'   data,
#'   session_weights,
#'   ow1,
#'   ow2
#' )
#' head(coa)
#' attr(coa, "weights")
#' colMeans(coa[row.names(attr(coa, "weights")[[2]])])

assess_coa <- function(data,
                       sw,
                       ow1,
                       ...) {

  dots <- list(...)
  ows <- c(list(ow1), dots)
  all_weights <- c(sw, unlist(ows, use.names = FALSE))

  # type
  if (!is.numeric(sw) || anyNA(sw) || !all(is.finite(sw)))
    stop("All weights must be finite numeric vectors without NA.")
  for (i in seq_along(ows))
    if (!is.numeric(ows[[i]]) || anyNA(ows[[i]]) || !all(is.finite(ows[[i]])))
      stop("All weights must be finite numeric vectors without NA.")

  # data.frame
  if (!is.data.frame(data))
    stop("`data` must be a data.frame.")
  if (!all(vapply(data, is.numeric, logical(1))))
    stop("`data` must contain only numeric grades.")

  data_matrix <- as.matrix(data)
  if (!all(is.finite(data_matrix)))
    stop("`data` contains non-finite values (NA/NaN/Inf).")

  # at least 2 sessions
  if (length(sw) <=  1)
    stop(
      "The length of `sw` should be at least 2."
    )
  if (ncol(data) <=  1)
    stop(
      "The number of columns in `data` should be at least 2."
    )

  for (i in seq_along(ows)) {
    if (length(ows[[i]]) <= 1)
      stop("The length of objective weights of each session should be at least 2.")
  }

  # equal length
  if (length(sw) !=  ncol(data))
    stop(
      "The length of `sw` is not equal to the number of columns in data."
    )
  if (length(sw) !=  length(ows))
    stop(
      "The length of `sw` must be equal to the number of ow* arguments."
    )
  for (i in seq_along(dots)) {
    if (length(ow1) != length(dots[[i]]))
      stop("All vectors in ows must have the same length.")
  }

  # weights sum to 1
  if (abs(sum(sw) - 1) > sqrt(.Machine$double.eps))
    stop("The sum of `sw` is not 1")
  if (any(abs(sapply(ows, sum) - 1) > sqrt(.Machine$double.eps)))
    stop("Not all objective_weights sum to 1.")

  # range
  if (any(all_weights < 0))
    stop("Not all weights are equal to or larger than 0")
  if (any(all_weights > 1))
    stop("Not all weights are equal to or smaller than 1")

  # objective (row) weights by session (column) matrix
  objective_weights_by_session <- matrix(
    unlist(ows, use.names = FALSE),
    ncol = length(sw),
    dimnames = (list(
      paste0("objective", 1:length(ow1)),
      paste0("session", 1:length(sw))
    ))
  )

  # check col names
  names_conflicted <- intersect(names(data), c("final", rownames(objective_weights_by_session)))
  if (length(names_conflicted) > 0L)
    stop("`data` columns must not use the following names: ",
         paste(sQuote(names_conflicted), collapse = ", "),
         "; these names are reserved for assess_coa()'s results.")
  if (anyDuplicated(names(data)) > 0L)
    stop("`data` columns must not use duplicated names.")

  # objective (row) weights weighted by session (column) weights
  objective_weights_weighted_by_session <- t(apply(
    objective_weights_by_session,
    1,
    FUN = function(x)
      x * sw
  ))

  if (abs(sum(objective_weights_weighted_by_session) - 1) > sqrt(.Machine$double.eps))
    stop("The sum of objective (row) weights weighted by session (column) weights is not 1")

  rowsum_weighted_objective_weights <- rowSums(objective_weights_weighted_by_session)

  if (any(rowsum_weighted_objective_weights <= 0))
    stop("Each objective must have at least one non-zero weight.")

  # objective achievement
  oa <- apply(
    objective_weights_weighted_by_session %*% t(data_matrix),
    2,
    FUN = function(x)
      x / (rowsum_weighted_objective_weights * 100)
  )

  # cbind
  coa <- cbind(
    data,
    final = data_matrix %*% matrix(sw, ncol = 1)[, 1],
    t(oa)
  )
  attr(coa, "weights") <- list(session_weights = sw,
                               objective_weights_by_session = objective_weights_by_session,
                               objective_weights_weighted_by_session = objective_weights_weighted_by_session)
  coa
}
