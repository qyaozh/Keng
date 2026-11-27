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
  stopifnot(is.numeric(q),
            is.numeric(nmeans),
            is.numeric(df),
            is.numeric(nranges),
            nmeans > 1,
            df > 0,
            nranges >= 1)
  method <- match.arg(method)
  vapply(q,
         function(qq) {
           # 支持域 q >= 0，负值密度为 0
           if (qq < 0) return(0)
           # 避免 0 处中心差分探到负值区，用右导数近似
           x0 <- max(qq, 1e-8)

           numDeriv::grad(function(x) ptukey(q = x, nmeans = nmeans, df = df, nranges = nranges, lower.tail = TRUE, log.p = FALSE),
                          x = x0,
                          method = method,
                          ...)},
         numeric(1))
}
