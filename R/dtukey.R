#' Density of the Studentized Range Distribution
#'
#' @param q Vector of quantiles.
#' @param nmeans Number of means (groups) being compared.
#' @param df Degrees of freedom for s (Error).
#' @param nranges Number of independent ranges (for simultaneous coverage). Default is 1.
#' @param method One of "Richardson", "simple", or "complex" indicating the method to use for the approximation.
#' @param ... Additional arguments passed to numDeriv::grad (usually not needed).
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
dtukey <- function(q, nmeans, df, nranges = 1, method = "Richardson", ...) {
  stopifnot(all(is.numeric(c(q, nmeans, df, nranges))),
            nmeans > 1, df > 0, nranges >= 1)
  method <- match.arg(method, c("Richardson", "simple"))
  F <- function(x) ptukey(x, nmeans, df, nranges, lower.tail = TRUE,  log.p = FALSE)
  S <- function(x) ptukey(x, nmeans, df, nranges, lower.tail = FALSE, log.p = FALSE)
  vapply(q, function(qq) {
    if (qq < 0) return(0)
    if (qq < 1e-4) return(numDeriv::grad(F, qq, method = method, side = 1, ...))
    if (qq < 4) numDeriv::grad(F, qq, method = method, ...)
    else       -numDeriv::grad(S, qq, method = method, ...)
  }, numeric(1))
}

