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
dtukey_base <- function(q, nmeans, df, nranges = 1) {
  vapply(q, function(qq) {
    if (qq < 0) return(0)
    env <- list2env(list(
      x = qq, nmeans = as.numeric(nmeans),
      df = as.numeric(df), nranges = as.numeric(nranges)
    ))
    g <- stats::numericDeriv(
      quote(stats::ptukey(x, nmeans, df, nranges, lower.tail = TRUE)),
      theta = "x", rho = env, central = TRUE
    )
    as.numeric(attr(g, "gradient"))
  }, numeric(1))
}

