#' Compare lm()'s fitted outputs using PRE and R-squared
#'
#' @param fitC The result of `lm()` of the Compact model (model C).
#' @param fitA The result of `lm()` of the Augmented model (model A).
#' @param n Sample size of the model C or model A.
#' Model C and model A must use the same sample, and hence have the same sample size.
#' Non-integer `n` is coerced to integer via `as.integer()`.
#' @param PC The number of parameters in model C. 0 <= `PC`.
#' Non-integer `PC` is coerced to integer via `as.integer()`.
#' @param PA The number of parameters in model A. `PC` < `PA` < `n`.
#' Non-integer `PA` is coerced to integer via `as.integer()`.
#' @param SSEC The Sum of Squared Errors (SSE) of model C. `SSEC` > `SSEA`.
#' @param SSEA The Sum of Squared Errors of model A. `SSEA` > 0.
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

compare_lm <- function(fitC=NULL, fitA=NULL, n=NULL, PC=NULL, PA=NULL, SSEC=NULL, SSEA=NULL, sig_level = 0.05) {
  stopifnot(is.numeric(sig_level),
            len1(sig_level),
            is.finite(sig_level),
            sig_level > 0,
            sig_level < 1)

  fit_args <- list(fitC, fitA)
  fit_null <- vapply(fit_args, is.null, logical(1))
  SSE_args <- list(n, PC, PA, SSEC, SSEA)
  SSE_null <- vapply(SSE_args, is.null, logical(1))

  fit_given   <- all(!fit_null)
  SSE_given   <- all(!SSE_null)
  fit_absent  <- all(fit_null)
  SSE_absent  <- all(SSE_null)

  if (!((fit_given && SSE_absent) || (fit_absent && SSE_given)))
    stop("Provide fitC and fitA, or provide n, PC, PA, SSEC, and SSEA instead.")
  else if (fit_given && SSE_absent) {

    # fitC and fitA have common columns that are identical
    mfC <- stats::model.frame(fitC)
    mfA <- stats::model.frame(fitA)
    commonNames <- intersect(names(mfC), names(mfA))
    if (!identical(mfC[commonNames], mfA[commonNames])) {
      stop("fitC and fitA must have common columns that are identical.")
    }

    # fitC and fitA have common response
    if (!identical(stats::model.response(mfC), stats::model.response(mfA))) {
      stop("`fitC` and `fitA` must use the same outcome variable.")
    }

    # Given fitC and fitA, compute SSEC and SSEA
    n <- stats::nobs(fitC)

    if (n != stats::nobs(fitA))
      stop("Sample size of model C must be equal to model A.")

    PC <- fitC$rank
    PA <- fitA$rank

    if (PC >= PA)
      stop("model C must have fewer parameters than model A.")

    df_M  <- n - 1
    df_C_M <- PC - 1
    df_C  <- n - PC
    df_A_M <- PA - 1
    df_A  <- n - PA

    SSEC <- sum(stats::resid(fitC)^2)
    SSEA <- sum(stats::resid(fitA)^2)

    # SSE of the mean model
    model_response <- stats::model.response(stats::model.frame(fitC))

    SSEM <- sum((model_response - mean(model_response))^2)

    # model C vs the mean model
    if (SSEM >= SSEC) {
      PRE_C <- 1 - SSEC / SSEM
      PRE_C_adj <- 1 - (1 - PRE_C) * (df_M / df_C)

      R_squared_C <- (SSEM - SSEC) / SSEM
      R_squared_adj_C <- 1 - (SSEC / df_C) / (SSEM / df_M)

      f_squared_C <- SSEM / SSEC - 1
      lambda_C <- f_squared_C * df_C

      if (PC - 1 > 0) {
        F_C <- ((SSEM - SSEC) / df_C_M) / (SSEC / df_C)
        p_C <- stats::pf(F_C, df_C_M, df_C, lower.tail = FALSE)
        power_post_C <- stats::pf(stats::qf(1 - sig_level, df_C_M, df_C),
                                  df_C_M,
                                  df_C,
                                  lambda_C,
                                  lower.tail = FALSE)
      }
      else {
        F_C <- NA
        p_C <- NA
        power_post_C <- NA
      }
    }
    else {
      PRE_C <- NA
      PRE_C_adj <- NA
      F_C <- NA
      p_C <- NA
      R_squared_C <- NA
      R_squared_adj_C <- NA
      f_squared_C <- NA
      lambda_C <- NA
      power_post_C <- NA
    }

    if (SSEM >= SSEA) {
      PRE_A <- 1 - SSEA / SSEM
      PRE_A_adj <- 1 - (1 - PRE_A) * (df_M / df_A)

      R_squared_A <- (SSEM - SSEA) / SSEM
      R_squared_adj_A <- 1 - (SSEA / df_A) / (SSEM / df_M)

      f_squared_A <- SSEM / SSEA - 1
      lambda_A <- f_squared_A * df_A

      if (PA - 1 > 0) {
        F_A <- ((SSEM - SSEA) / df_A_M) / (SSEA / df_A)
        p_A <- stats::pf(F_A, df_A_M, df_A, lower.tail = FALSE)
        power_post_A <- stats::pf(stats::qf(1 - sig_level, df_A_M, df_A),
                                  df_A_M,
                                  df_A,
                                  lambda_A,
                                  lower.tail = FALSE)
      }
      else {
        F_A <- NA
        p_A <- NA
        power_post_A <- NA
      }
    }
    else {
      PRE_A <- NA
      PRE_A_adj <- NA
      F_A <- NA
      p_A <- NA
      R_squared_A <- NA
      R_squared_adj_A <- NA
      f_squared_A <- NA
      lambda_A <- NA
      power_post_A <- NA
    }
  }
  else {
    # fitC and fitA are not given, assign NAs to R-squared
    SSEM <- NA

    PRE_C <- NA
    PRE_C_adj <- NA
    F_C <- NA
    p_C <- NA
    R_squared_C <- NA
    R_squared_adj_C <- NA
    f_squared_C <- NA
    lambda_C <- NA
    power_post_C <- NA

    PRE_A <- NA
    PRE_A_adj <- NA
    F_A <- NA
    p_A <- NA
    R_squared_A <- NA
    R_squared_adj_A <- NA
    f_squared_A <- NA
    lambda_A <- NA
    power_post_A <- NA

    # check arguments
    stopifnot(
      all(vapply(SSE_args, len1, logical(1))),
      all(vapply(SSE_args, is.numeric, logical(1))),
      all(vapply(SSE_args, is.finite, logical(1))),

      # range
      SSEC > SSEA,
      SSEA > 1e-12 * SSEC
    )

    # convert n to integer
    n <- as.integer(n)
    PC <- as.integer(PC)
    PA <- as.integer(PA)

    # check the validity of arguments
    stopifnot(
      PC >= 0,
      PC < PA,
      n > PA)
  }

  # PRE for two sets of arguments
  df_M <- n - 1
  df_C  <- n - PC
  df_A  <- n - PA
  df_A_C <- PA - PC

  PRE <- 1 - SSEA/SSEC
  f_squared <- PRE/(1 - PRE)
  lambda <- f_squared*df_A
  F <- ((SSEC - SSEA)/df_A_C )/(SSEA/df_A)
  p <- stats::pf(F, df_A_C , df_A, lower.tail = FALSE)
  power_post <- stats::pf(stats::qf(1-sig_level, df_A_C , df_A), df_A_C, df_A, lambda, lower.tail = FALSE)
  PRE_adj <- 1 - (1 - PRE)*(df_C/df_A)

  # Return
  matrix(
    c(       SSEM, n,       1,    df_M,                         NA,          NA,              NA,    NA,  NA,  NA,        NA,           NA,
             SSEC, n,      PC,    df_C,                R_squared_C, f_squared_C, R_squared_adj_C, PRE_C, F_C, p_C, PRE_C_adj, power_post_C,
             SSEA, n,      PA,    df_A,                R_squared_A, f_squared_A, R_squared_adj_A, PRE_A, F_A, p_A, PRE_A_adj, power_post_A,
      SSEC - SSEA, n, PA - PC,  df_A_C,  R_squared_A - R_squared_C,   f_squared,              NA,   PRE,   F,   p,   PRE_adj,   power_post),
    ncol = 4,
    dimnames = list(
      c("SSE", "n", "Number of parameters", "df", "R_squared", "f_squared", "R_squared_adj", "PRE", "F(PA-PC,n-PA)", "p", "PRE_adj", "power_post"),
      c("Baseline", "C", "A", "A vs. C")
    ))
}
