#' Plot the power against the sample size for the Keng_power class
#'
#' @param x The output object of `power_r()` or `power_lm()`.
#' @param ... Further arguments passed to or from other methods. Currently ignored.
#'
#' @return A plot of power against sample size.
#' @export
#'
#' @examples plot(power_lm())
#' out <- power_r(0.2)
#' plot(out)
plot.Keng_power <- function(x, ...) {
  stopifnot("Keng_power" %in% class(x))

  # select 100 rows
  if (nrow(x$priori) > 100) {
    x$priori <- x$priori[unique(round(seq(1, nrow(x$priori), length.out = 100))), ]
  }

  labels <- switch(x$method,
                   power_r = paste0("Note. ",
                                    "r = ", x$r, ", ",
                                    "sig_level = ", x$sig_level, ", ",
                                    "planned sample size = ", x$minimum, "."),
                   power_lm = paste0("Note. ",
                                     "PRE = ", x$PRE, ", ",
                                     "PC = ", x$PC, ", ", "PA = ", x$PA, ", ",
                                     "sig_level = ", x$sig_level, ", ",
                                     "planned sample size = ", x$minimum, "."))
  graphics::plot(
    formula = power_i ~ n_i,
    data = x$priori,
    pch = 20,
    col = "#1661AB",
    xlab = "Sample Size",
    ylim = c(0, 1),
    ylab = "Power"
  )

  if (!is.na(x$minimum)) {
  graphics::abline(h = x$power, v = x$minimum,
                   lwd = 2, lty = 3, col = "#FCC307")
  graphics::text(x = x$minimum, y = 0.05,
                 labels = x$minimum, col = "#FCC307")
  }

  graphics::title(main = "Power ~ Sample Size", sub = labels,
                  col.sub = "#A7535A")
  invisible(NULL)
}
