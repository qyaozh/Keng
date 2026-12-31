
#' Assess course objective achievement
#'
#' @param dat A wide-format data.frame that only contains students' scores,
#' with one column per session.
#' @param sw A vector that weights sessions for the final grade.
#' The length of `sw` is the number of sessions. `sw` >= 2.
#' The range of each weight must be \[0, 1\].
#' The sum of `sw` must be 1.
#' @param point A numeric vector of maximum possible scores for sessions.
#' The length of `point` is the number of sessions.
#' Typically the score for each session is 100.
#' @param ow1 A vector that weights course objectives for session 1.
#' The length of `ow1` is the number of course objectives.
#' The range of each weight must be \[0, 1\]. The sum of `ow1` must be 1.
#' @param ... ow2, ow3, ...
#' Other vectors that weight course objectives for session2, session3, ...
#' The number of ow* arguments must be equal to the length of `sw`.
#'
#' @returns A data.frame containing grades of each session, final grades, and achievements of each
#' objective. This data.frame also has an attribute named "weights" that contains a list of
#' session_weights, objective_weights_by_session, and objective_weights_weighted_by_session
#' @export
#'
#' @examples dat <- data.frame(
#'   session1 = 60 + sample.int(40, 100, 1),
#'   session2 = 60 + sample.int(40, 100, 1)
#' )
#' sw <- c(0.4, 0.6)
#' point <- c(100, 100)
#' ow1 <- c(0.1, 0.4, 0.5)
#' ow2 <- c(0.2, 0.2, 0.6)
#' coa <- assess_coa(
#'   dat,
#'   sw,
#'   point,
#'   ow1,
#'   ow2
#' )
#' head(coa)
#' attr(coa, "weights")
#' colMeans(coa[row.names(attr(coa, "weights")[[2]])])

assess_coa <- function(dat,
                       sw,
                       point,
                       ow1,
                       ...) {

  dots <- list(...)
  ows <- c(list(ow1), dots)
  all_weights <- c(sw, unlist(ows, use.names = FALSE))

  # sw type
  if (!is_num(sw))
    stop("sw must be a numeric vector without NA.")
  # ows type
  if (!all(vapply(ows, is_num, logical(1))))
    stop("ow* must be a numeric vector without NA.")
  # point type
  if (!is_num(point))
    stop("point must be a numeric vector without NA.")

  # data.frame
  if (!is.data.frame(dat))
    stop("dat must be a data.frame.")
  if (!all(vapply(dat, is_num, logical(1))))
    stop("All columns of dat must be numeric vectors without NA.")
  if (!all(sweep(dat, 2, point, "<=")))
    stop("All score in dat must be less or equal to the maximum possible scores in `point`.")

  # at least 2 sessions
  if (length(sw) <=  1)
    stop("The length of sw must be at least 2.")
  if (ncol(dat) <=  1)
    stop("The number of columns in dat must be at least 2.")
  if (length(point) <=  1)
    stop("The length of point must be at least 2.")

  if (!all(vapply(ows, function(x) length(x) >= 2, logical(1))))
    stop("The length of objective weights of each session must be at least 2.")

  # equal length
  if (length(sw) !=  ncol(dat))
    stop("The length of sw is not equal to the number of columns in dat.")
  if (length(sw) !=  length(ows))
    stop("The length of sw must be equal to the number of ow* arguments.")
  if (!all(vapply(dots, function(x) length(x) == length(ow1), logical(1))))
    stop("All vectors in ows must have the same length.")
  if (length(sw) !=  length(point))
    stop("The length of point must be equal to the number of sessions.")

  # weights sum to 1
  if (abs(sum(sw) - 1) > sqrt(.Machine$double.eps))
    stop("The sum of sw must be 1.")
  if (any(abs(vapply(ows, sum, numeric(1)) - 1) > sqrt(.Machine$double.eps)))
    stop("All objective_weights must sum to 1.")

  # range
  if (any(all_weights < 0))
    stop("All weights must be equal to or larger than 0.")
  if (any(all_weights > 1))
    stop("All weights must be equal to or smaller than 1")
  if (any(point <= 0))
    stop("Each value in `point` is typically 100, and must be larger than 0.")

  # objective (row) weights by session (column) matrix
  objective_weights_by_session <- matrix(
    unlist(ows, use.names = FALSE),
    ncol = length(sw),
    dimnames = (list(
      paste0("objective", 1:length(ow1)),
      names(dat))
    ))

  # check dat col names
  names_conflicted <- intersect(names(dat), c("total", rownames(objective_weights_by_session)))
  if (length(names_conflicted) > 0L)
    stop("dat columns must not use the following names: ",
         paste(sQuote(names_conflicted), collapse = ", "),
         "; these names are reserved for assess_coa()'s results.")
  if (anyDuplicated(names(dat)) > 0L)
    stop("dat columns must not use duplicated names.")

  if (!all(rowSums(objective_weights_by_session) > 0))
    stop("Each row sum of objective_weights_by_session must be larger than 0.")

  # objective (row) weights weighted by session (column) weights
  objective_weights_weighted_by_session <- sweep(objective_weights_by_session, 2, sw, "*")

  if (abs(sum(objective_weights_weighted_by_session) - 1) > sqrt(.Machine$double.eps))
    stop("The sum of objective (row) weights weighted by session (column) weights must be 1.")

  # objective achievement
  dat_matrix <- data.matrix(dat)
  rates_matrix <- sweep(dat_matrix, 2, point, "/")
  oa_absolute <- objective_weights_weighted_by_session %*% t(rates_matrix)
  rsum_objective_weights_weighted_by_session <- rowSums(objective_weights_weighted_by_session)
  oa <- t(sweep(oa_absolute, 1, rsum_objective_weights_weighted_by_session, "/"))
  total <- dat_matrix %*% sw

  # cbind
  coa <- cbind(
    dat,
    total,
    oa
  )
  attr(coa, "weights") <- list(session_weights = sw,
                               objective_weights_by_session = objective_weights_by_session,
                               objective_weights_weighted_by_session = objective_weights_weighted_by_session)
  coa
}
