#' Density of the Studentized Range Distribution
#'
#' @param q Vector of quantiles.
#' @param nmeans Number of means (groups) being compared. Greater than 1. Internally coerced to integer.
#' @param df Degrees of freedom for s (Error). Should be equal to or greater than 2.
#' @param nranges Number of independent ranges (for simultaneous coverage).
#' Should be equal to or greater than 1. Default is 1. Internally coerced to integer.
#'
#' @return Density of the Studentized range distribution.
#'
#' @references Copenhaver, M.D., & Holland, B. (1988).
#' Computation of the distribution of the maximum studentized range statistic
#' with application to multiple significance testing of simple effects.
#' *Journal of Statistical Computation and Simulation*, *30*(1), 1-15.
#'
#' @export
#'
#' @examples dtukey(1, 3, 196)
dtukey <- function(q, nmeans, df, nranges = 1L) {

  arguments <- list(nmeans, df, nranges)

  stopifnot(

    all(vapply(arguments, is_scalar, logical(1))),
    all(vapply(arguments, is.numeric, logical(1))),
    is_num(q),

    df >= 2,

    length(q) > 0L,
    all(is.finite(q))
  )

  nmeans <- as.integer(nmeans)
  nranges <- as.integer(nranges)

  # as.integer(.Machine$integer.max) gives NA
  stopifnot(!is.na(nmeans),
            !is.na(nranges),
            nmeans > 1,
            nranges >= 1)

  env <- list2env(list(
    q = NULL, nmeans = nmeans, df = df, nranges = nranges
  ))

  dfunction <- function(q, eps = .Machine$double.eps^(1/3), central = TRUE, dir = 1, lower.tail = TRUE) {
    env$q <- q
    g <- stats::numericDeriv(
      bquote(stats::ptukey(q = q, nmeans = nmeans, df = df, nranges = nranges, lower.tail = .(lower.tail))),
      theta = "q",
      rho = env,
      eps = eps,
      central = central,
      dir = dir
    )
    as.numeric(attr(g, "gradient"))
  }

  # numericDeriv() do not accept integer q
  vapply(as.numeric(q), function(qi) {
    if (qi < 0)
      return(0)
    else if (qi == 0)
      return(max(0, dfunction(q = qi, eps = 1e-9, central = FALSE, dir = 1)))
    else if (qi <= .Machine$double.xmin)
      return(max(0, dfunction(q = qi, eps = 1e-9/.Machine$double.xmin, central = FALSE, dir = 1)))
    else if (qi <= .Machine$double.eps^(1/3))
      return(max(0, dfunction(q = qi, eps = 1e-9/qi, central = FALSE, dir = 1)))
    else {
      # for right extreme p
      p_right <- stats::ptukey(q = qi, nmeans = nmeans, df = df, nranges = nranges, lower.tail = FALSE)
      if (p_right <= 1e-12)
        return(0)
      if (p_right < 0.5)
        d <- -dfunction(qi, central = TRUE, lower.tail = FALSE)
      else
        d <- dfunction(qi, central = TRUE)
      return(max(0, d))
      }
    },
  numeric(1))
}
