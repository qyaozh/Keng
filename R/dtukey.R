#' Density of the Studentized Range Distribution
#'
#' @param q Vector of quantiles.
#' @param nmeans Number of means (groups) being compared.
#' @param df Degrees of freedom for s (Error).
#' @param nranges Number of independent ranges (for simultaneous coverage). Default is 1.
#'
#' @return Density of the Studentized Range Distribution.
#'
#' @references Copenhaver MD, Holland B (1988).
#' Computation of the distribution of the maximum studentized range statistic
#' with application to multiple significance testing of simple effects.
#' *Journal of Statistical Computation and Simulation*, *30*(1), 1–15.
#'
#' @export
#'
#' @examples dtukey(1, 3, 196)
dtukey <- function(q, nmeans, df, nranges = 1) {
  stopifnot(
    is.numeric(q),
    is.numeric(nmeans), is.numeric(df), is.numeric(nranges),
    nmeans > 1, df > 0, nranges >= 1
  )

  h  <- .Machine$double.eps^(1/3)    # ~6.06e-6, central step
  h1 <- 1e-5                         # one-sided step near the boundary

  vapply(as.numeric(q), function(qq) {
    if (qq < 0) return(0)

    env <- list2env(list(
      x = qq, nmeans = nmeans, df = df, nranges = nranges
    ))

    d_lower <- function(central, eps, dir = 1) {
      g <- stats::numericDeriv(
        quote(stats::ptukey(x, nmeans, df, nranges, lower.tail = TRUE)),
        theta = "x", rho = env,
        central = central, eps = eps, dir = dir
      )
      as.numeric(attr(g, "gradient"))
    }

    d_upper <- function(eps) {
      g <- stats::numericDeriv(
        quote(stats::ptukey(x, nmeans, df, nranges, lower.tail = FALSE)),
        theta = "x", rho = env,
        central = TRUE, eps = eps
      )
      as.numeric(attr(g, "gradient"))
    }

    if (qq < h) {
      # Boundary: a central step would probe x - h < 0, where the lower-tail
      # CDF is flat at 0, halving the density. Use a right-sided difference.
      d_lower(central = FALSE, eps = h1, dir = 1)
    } else if (stats::ptukey(qq, nmeans, df, nranges, lower.tail = TRUE) <= 0.5) {
      # Left / central region: lower-tail probability is the smaller one.
      d_lower(central = TRUE, eps = h)
    } else {
      # Right tail: upper-tail probability is the smaller one. Its derivative
      # is -f(q), so negate to recover the density.
      -d_upper(eps = h)
    }
  }, numeric(1))
}
