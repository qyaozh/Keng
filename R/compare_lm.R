#' Compare lm()'s fitted outputs using PRE and R-squared
#'
#' @param fitc The result of `lm()` of the Compact model (model C).
#' @param fita The result of `lm()` of the Augmented model (model A).
#' @param n Sample size of the model C or model A.
#' Model C and model A must use the same sample, and hence have the same sample size.
#' Non-integer `n` is coerced to integer via `as.integer()`.
#' @param pc The number of parameters in model C. 0 <= `pc`.
#' Non-integer `PC` is coerced to integer via `as.integer()`.
#' @param pa The number of parameters in model A. `pc` < `pa` < `n`.
#' Non-integer `PA` is coerced to integer via `as.integer()`.
#' @param ssec The Sum of Squared Errors (SSE) of model C. `ssec` > `ssea`.
#' @param ssea The Sum of Squared Errors of model A. `ssea` > 0.
#' @param sig_level Significance level. 0 < `sig_level` < 1. The default value is 0.05.
#'
#' @details `compare_lm()` compares model A with model C using PRE (Proportional Reduction in Error), R-squared, f_squared, and post-hoc power.
#' PRE is partial R-squared (called partial Eta-squared in Anova).
#' There are two ways of using `compare_lm()`.
#' The 1st is giving `compare_lm()` `fitC` and `fitA`.
#' The 2nd is giving `n`, `PC`, `PA`, `SSEC`, and `SSEA`.
#' The 1st way is more convenient, and it minimizes precision loss by omitting copying-and-pasting.
#' Note that the F-tests for PRE and that for R-squared change are equivalent.
#' Please refer to Judd et al. (2017) for more details about PRE, and refer to Aberson (2019) for more details about f_squared and post-hoc power.
#'
#' @references Aberson, C. L. (2019). *Applied power analysis for the behavioral sciences*. Routledge.
#'
#' Judd, C. M., McClelland, G. H., & Ryan, C. S. (2017). *Data analysis: A model Comparison approach to regression, ANOVA, and beyond*. Routledge.
#'
#' @return A matrix with 12 rows and 4 columns.
#' The 1st column reports information for the baseline model (intercept-only model),
#' the 2nd for model C, the 3rd for model A, and the 4th for the change (model A vs. model C).
#' SSE (Sum of Squared Errors), sample size n, df of SSE, and the number of parameters for baseline model, model C,
#' model A, and change (model A vs. model C) are reported in rows 1-3.
#' The information in the 4th column is all for the change; put differently,
#' these results could quantify the effect of one or a set of new parameters model A has but model C doesn't.
#' If fitC and fitA are not inferior to the intercept-only model,
#' R-squared, Adjusted R-squared, PRE, PRE_adjusted, and f_squared for the full model
#' (compared with the baseline model) are reported for model C and model A.
#' If model C or model A has at least one predictor, F-test with p,
#' and post-hoc power is computed for the corresponding full model.
#'
#' @export
#'
#' @examples
#' x1 <- rnorm(193)
#' x2 <- rnorm(193)
#' y <- 0.3 + 0.2*x1 + 0.1*x2 + rnorm(193)
#' dat <- data.frame(y, x1, x2)
#' # Fix the intercept to constant 1 using I().
#' fit1 <- lm(I(y - 1) ~ 0, dat)
#' # Free the intercept.
#' fit2 <- lm(y ~ 1, dat)
#' compare_lm(fit1, fit2)
#' # One predictor.
#' fit3 <- lm(y ~ x1, dat)
#' compare_lm(fit2, fit3)
#' # Fix the intercept to 0.3 using offset().
#' intercept <- rep(0.3, 193)
#' fit4 <- lm(y ~ 0 + x1 + offset(intercept), dat)
#' compare_lm(fit4, fit3)
#' # Two predictors.
#' fit5 <- lm(y ~ x1 + x2, dat)
#' compare_lm(fit2, fit5)
#' compare_lm(fit3, fit5)
#' # Fix the slope of x2 to 0.05 using offset().
#' fit6 <- lm(y ~ x1 + offset(0.05*x2), dat)
#' compare_lm(fit6, fit5)

compare_lm <- function(fitc=NULL, fita=NULL, n=NULL, pc=NULL, pa=NULL, ssec=NULL, ssea=NULL, sig_level = 0.05) {
  stopifnot(is.numeric(sig_level),
            is_scalar(sig_level),
            sig_level > 0,
            sig_level < 1)

  fit_args <- list(fitc, fita)
  fit_null <- vapply(fit_args, is.null, logical(1))
  sse_args <- list(n, pc, pa, ssec, ssea)
  sse_null <- vapply(sse_args, is.null, logical(1))

  fit_given   <- all(!fit_null)
  sse_given   <- all(!sse_null)
  fit_absent  <- all(fit_null)
  sse_absent  <- all(sse_null)

  if (!((fit_given && sse_absent) || (fit_absent && sse_given)))
    stop("Provide fitC and fitA, or provide n, PC, PA, SSEC, and SSEA instead.")
  else if (fit_given && sse_absent) {

    stopifnot(inherits(fitc, "lm") && inherits(fita, "lm"))

    # Given fitC and fitA, compute SSEC and SSEA
    n <- stats::nobs(fitc)

    if (n != stats::nobs(fita))
      stop("Sample size of model C must be equal to model A.")

    pc <- fitc$rank
    pa <- fita$rank

    if (pc >= pa)
      stop("model C must have fewer parameters than model A.")

    df_m  <- n - 1
    df_c_m <- pc - 1
    df_c  <- n - pc
    df_a_m <- pa - 1
    df_a  <- n - pa

    ssec <- sum(stats::residuals(fitc, type = "response")^2)
    ssea <- sum(stats::residuals(fita, type = "response")^2)

    stopifnot(
      ssec > ssea,
      ssea > 1e-12 * ssec)

    # SSE of the mean model
    model_response <- stats::model.response(stats::model.frame(fitc))

    ssem <- sum((model_response - mean(model_response))^2)

    # model C vs the mean model
    if (ssem >= ssec) {
      pre_c <- 1 - ssec / ssem
      pre_c_adj <- 1 - (1 - pre_c) * (df_m / df_c)

      r_squared_c <- (ssem - ssec) / ssem
      r_squared_adj_c <- 1 - (ssec / df_c) / (ssem / df_m)

      f_squared_c <- ssem / ssec - 1
      lambda_c <- f_squared_c * df_c

      if (pc - 1 > 0) {
        F_c <- ((ssem - ssec) / df_c_m) / (ssec / df_c)
        p_c <- stats::pf(F_c, df_c_m, df_c, lower.tail = FALSE)
        power_post_c <- stats::pf(stats::qf(1 - sig_level, df_c_m, df_c),
                                  df_c_m,
                                  df_c,
                                  lambda_c,
                                  lower.tail = FALSE)
      }
      else {
        F_c <- NA
        p_c <- NA
        power_post_c <- NA
      }
    }
    else {
      pre_c <- NA
      pre_c_adj <- NA
      F_c <- NA
      p_c <- NA
      r_squared_c <- NA
      r_squared_adj_c <- NA
      f_squared_c <- NA
      lambda_c <- NA
      power_post_c <- NA
    }

    if (ssem >= ssea) {
      pre_a <- 1 - ssea / ssem
      pre_a_adj <- 1 - (1 - pre_a) * (df_m / df_a)

      r_squared_a <- (ssem - ssea) / ssem
      r_squared_adj_a <- 1 - (ssea / df_a) / (ssem / df_m)

      f_squared_a <- ssem / ssea - 1
      lambda_a <- f_squared_a * df_a

      if (pa - 1 > 0) {
        F_a <- ((ssem - ssea) / df_a_m) / (ssea / df_a)
        p_a <- stats::pf(F_a, df_a_m, df_a, lower.tail = FALSE)
        power_post_a <- stats::pf(stats::qf(1 - sig_level, df_a_m, df_a),
                                  df_a_m,
                                  df_a,
                                  lambda_a,
                                  lower.tail = FALSE)
      }
      else {
        F_a <- NA
        p_a <- NA
        power_post_a <- NA
      }
    }
    else {
      pre_a <- NA
      pre_a_adj <- NA
      F_a <- NA
      p_a <- NA
      r_squared_a <- NA
      r_squared_adj_a <- NA
      f_squared_a <- NA
      lambda_a <- NA
      power_post_a <- NA
    }
  }
  else {
    # fitC and fitA are not given, assign NAs to R-squared
    ssem <- NA

    pre_c <- NA
    pre_c_adj <- NA
    F_c <- NA
    p_c <- NA
    r_squared_c <- NA
    r_squared_adj_c <- NA
    f_squared_c <- NA
    lambda_c <- NA
    power_post_c <- NA

    pre_a <- NA
    pre_a_adj <- NA
    F_a <- NA
    p_a <- NA
    r_squared_a <- NA
    r_squared_adj_a <- NA
    f_squared_a <- NA
    lambda_a <- NA
    power_post_a <- NA

    # check arguments
    stopifnot(
      all(vapply(sse_args, is_scalar, logical(1))),
      all(vapply(sse_args, is.numeric, logical(1))),

      # range
      ssec > ssea,
      ssea > 1e-12 * ssec
    )

    # convert to integer
    n <- as.integer(n)
    if (is.na(n)) stop("as.integer(n) is NA.")
    pc <- as.integer(pc)
    if (is.na(pc)) stop("as.integer(pc) is NA.")
    pa <- as.integer(pa)
    if (is.na(pa)) stop("as.integer(pa) is NA.")

    # check the validity of arguments
    stopifnot(
      pc >= 0,
      pc < pa,
      n > pa)
  }

  # PRE for two sets of arguments
  df_m <- n - 1
  df_c  <- n - pc
  df_a  <- n - pa
  df_a_c <- pa - pc

  pre <- 1 - ssea/ssec
  f_squared <- pre/(1 - pre)
  lambda <- f_squared*df_a
  F <- ((ssec - ssea)/df_a_c )/(ssea/df_a)
  p <- stats::pf(F, df_a_c , df_a, lower.tail = FALSE)
  power_post <- stats::pf(stats::qf(1-sig_level, df_a_c , df_a), df_a_c, df_a, lambda, lower.tail = FALSE)
  pre_adj <- 1 - (1 - pre)*(df_c/df_a)

  # Return
  matrix(
    c(       ssem, n,       1,    df_m,                         NA,          NA,              NA,    NA,  NA,  NA,        NA,           NA,
             ssec, n,      pc,    df_c,                r_squared_c, f_squared_c, r_squared_adj_c, pre_c, F_c, p_c, pre_c_adj, power_post_c,
             ssea, n,      pa,    df_a,                r_squared_a, f_squared_a, r_squared_adj_a, pre_a, F_a, p_a, pre_a_adj, power_post_a,
      ssec - ssea, n, pa - pc,  df_a_c,  r_squared_a - r_squared_c,   f_squared,              NA,   pre,   F,   p,   pre_adj,   power_post),
    ncol = 4,
    dimnames = list(
      c("SSE", "n", "Number of parameters", "df", "R_squared", "f_squared", "R_squared_adj", "PRE", "F(PA-PC,n-PA)", "p", "PRE_adj", "power_post"),
      c("Baseline", "C", "A", "A vs. C")
    ))
}
