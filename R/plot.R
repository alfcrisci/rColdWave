#' Plot a cold season
#'
#' Draws the daily value used by the classification, its threshold and
#' highlights critical days and cold-wave days for one cold season
#' (by default November-March).
#'
#' @param cw data.frame Output of \code{\link{calculate_CWdays}}.
#' @param season character Cold season, e.g. \code{"1984/1985"}
#'   (see \code{\link{cold_season}}).
#' @param months numeric Months shown. Default \code{c(11, 12, 1, 2, 3)}.
#' @param main character Title. Default builds one from season and method.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#' @return Invisibly, the subset of \code{cw} that was plotted.
#' @examples
#' fp <- firenze_peretola_gsod_1979_2015
#' clim <- create_clim_param_CW(fp)
#' cw <- calculate_CWdays(fp, clim)
#' plot_cold_season(cw, "1984/1985")
#' @export
plot_cold_season <- function(cw, season, months = c(11, 12, 1, 2, 3),
                             main = NULL, ...) {
  sub <- cw[cold_season(cw$date) == season & cw$mese %in% months, , drop = FALSE]
  if (nrow(sub) == 0) stop("No data for season ", season, call. = FALSE)
  if (is.null(main)) {
    main <- paste0("Cold season ", season, " - method ",
                   attr(cw, "method"), ", P", attr(cw, "P_intensity"))
  }
  rng <- range(c(sub$value, sub$threshold), na.rm = TRUE)
  graphics::plot(sub$date, sub$value, type = "n", ylim = rng,
                 xlab = "", ylab = "Temperature (\u00b0C)", main = main, ...)
  cwd <- sub$date[sub$CWDay == 1]
  if (length(cwd)) {
    graphics::rect(cwd - 0.5, rng[1] - 1, cwd + 0.5, rng[2] + 1,
                   col = grDevices::adjustcolor("#2E6FBA", 0.25), border = NA)
  }
  graphics::lines(sub$date, sub$threshold, col = "#2E6FBA", lwd = 2, lty = 2)
  graphics::lines(sub$date, sub$value, col = "grey20", lwd = 1.5)
  crit <- sub$CritDay == 1
  graphics::points(sub$date[crit], sub$value[crit], pch = 19, col = "#1B3A6B", cex = 0.7)
  graphics::legend("topright", bty = "n", cex = 0.8,
                   legend = c("value", "threshold", "critical day", "cold-wave day"),
                   col = c("grey20", "#2E6FBA", "#1B3A6B",
                           grDevices::adjustcolor("#2E6FBA", 0.25)),
                   lty = c(1, 2, NA, NA), pch = c(NA, NA, 19, 15),
                   pt.cex = c(NA, NA, 0.7, 2), lwd = c(1.5, 2, NA, NA))
  invisible(sub)
}
