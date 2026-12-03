#' Wind chill temperature
#'
#' Wind chill equivalent temperature (JAG/TI formula, adopted in 2001 by
#' Environment Canada and the US National Weather Service).
#'
#' \deqn{WCT = 13.12 + 0.6215 T - 11.37 V^{0.16} + 0.3965 T V^{0.16}}
#' with \eqn{T} in degrees Celsius and \eqn{V} the wind speed at 10 m in km/h.
#' The formula is defined for \eqn{T \le 10} degrees C and
#' \eqn{V > 4.8} km/h; outside that range the air temperature is returned
#' unchanged.
#'
#' @param t numeric Air temperature (degrees C).
#' @param v numeric Wind speed (m/s, as in the \code{vmed} column used by the
#'   package). Use \code{units = "kmh"} if it is already in km/h.
#' @param units character Units of \code{v}: \code{"ms"} (default) or \code{"kmh"}.
#' @param digits integer Rounding digits. Default 1.
#' @return numeric vector of wind chill temperatures (degrees C).
#' @references Osczevski R., Bluestein M. (2005). The new wind chill
#'   equivalent temperature chart. Bulletin of the American Meteorological
#'   Society, 86(10), 1453-1458.
#' @examples
#' wind_chill(-5, 5)          # -5 degrees C with 5 m/s of wind
#' wind_chill(c(0, 12), c(10, 10))
#' @export
wind_chill <- function(t, v, units = c("ms", "kmh"), digits = 1) {
  units <- match.arg(units)
  vk <- if (units == "ms") v * 3.6 else v
  v16 <- vk^0.16
  wc <- 13.12 + 0.6215 * t - 11.37 * v16 + 0.3965 * t * v16
  out <- ifelse(!is.na(t) & !is.na(vk) & t <= 10 & vk > 4.8, wc, t)
  round(out, digits)
}
