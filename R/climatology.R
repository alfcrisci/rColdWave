#' Climatological thresholds for cold-wave detection
#'
#' Computes, from a reference period of a daily series, the low percentiles
#' (and the median) of minimum, maximum and mean temperature and, if wind
#' is available, of the wind chill computed on the minimum temperature.
#' Daily thresholds use a centred moving window of \code{2 * window_days + 1}
#' days on a 365-day calendar; monthly thresholds use all the days of the month.
#'
#' @param data data.frame Daily series with columns \code{date} (YYYY-MM-DD),
#'   \code{tmin}, \code{tmax}, \code{tmed} and optionally \code{vmed}
#'   (wind speed, m/s).
#' @param name character Name of the location, used only when
#'   \code{save_clim = TRUE}.
#' @param yiniclim numeric First year of the reference period. Default 1981.
#' @param yfinclim numeric Last year of the reference period. Default 2010.
#' @param PT numeric Low percentiles to compute (in percent). Default
#'   \code{c(10, 5, 2)}. The median (50) is always added.
#' @param window_days integer Half width (days) of the moving window for the
#'   daily climatology. Default 15 (31-day window).
#' @param qtype integer Quantile algorithm passed to
#'   \code{\link[stats]{quantile}}. Default 8 (median-unbiased, as in climdex).
#' @param save_clim logical If \code{TRUE} saves daily and monthly tables as
#'   RDS and CSV in the working directory. Default \code{FALSE}.
#' @return A list with \code{DAYCLIM} (365 rows) and \code{MONCLIM} (12 rows).
#'   Column names follow the pattern \code{<Var>_P<pct>_<DAY|MON>}, e.g.
#'   \code{Tmin_P10_DAY}, where Var is \code{Tmin}, \code{Tmax}, \code{Tmed}
#'   or \code{WCmin}.
#' @examples
#' fp <- firenze_peretola_gsod_1979_2015
#' clim <- create_clim_param_CW(fp, yiniclim = 1981, yfinclim = 2010)
#' head(clim$DAYCLIM[, c("id", "Tmin_P10_DAY", "Tmax_P10_DAY")])
#' @export
create_clim_param_CW <- function(data,
                                 name = "station",
                                 yiniclim = 1981,
                                 yfinclim = 2010,
                                 PT = c(10, 5, 2),
                                 window_days = 15,
                                 qtype = 8,
                                 save_clim = FALSE) {
  check_daily_df(data, c("tmin", "tmax", "tmed"))
  if (any(PT <= 0 | PT >= 100)) stop("`PT` values must be between 0 and 100.", call. = FALSE)

  dates <- as.Date(data$date)
  years <- as.numeric(format(dates, "%Y"))
  ref_years <- seq(yiniclim, yfinclim)
  if (!all(ref_years %in% years)) {
    stop("Reference period ", yiniclim, "-", yfinclim,
         " not fully covered by the data: please refine the year range.",
         call. = FALSE)
  }

  ref <- data[years %in% ref_years, , drop = FALSE]
  ref$yday365 <- yday365(ref$date)
  ref$mese <- as.numeric(format(as.Date(ref$date), "%m"))

  vars <- c("tmin", "tmax", "tmed")
  if ("vmed" %in% names(ref)) {
    ref$wcmin <- wind_chill(ref$tmin, ref$vmed)
    vars <- c(vars, "wcmin")
  }

  probs <- sort(unique(c(50, PT)), decreasing = TRUE)

  q_fun <- function(x) {
    if (sum(!is.na(x)) < 10) return(rep(NA_real_, length(probs)))
    as.numeric(stats::quantile(x, probs / 100, na.rm = TRUE, type = qtype))
  }

  # Daily climatology ---------------------------------------------------------
  idx_by_day <- split(seq_len(nrow(ref)), factor(ref$yday365, levels = 1:365))
  day_tab <- data.frame(id = 1:365)
  for (v in vars) {
    m <- t(vapply(1:365, function(d) {
      rows <- unlist(idx_by_day[doy_window(d, window_days)], use.names = FALSE)
      q_fun(ref[[v]][rows])
    }, numeric(length(probs))))
    colnames(m) <- paste0(clim_prefix(v), "_P", probs, "_DAY")
    day_tab <- cbind(day_tab, round(m, 2))
  }

  # Monthly climatology -------------------------------------------------------
  mon_tab <- data.frame(id = 1:12)
  for (v in vars) {
    m <- t(vapply(1:12, function(mm) q_fun(ref[[v]][ref$mese == mm]),
                  numeric(length(probs))))
    colnames(m) <- paste0(clim_prefix(v), "_P", probs, "_MON")
    mon_tab <- cbind(mon_tab, round(m, 2))
  }

  attr(day_tab, "reference") <- c(yiniclim, yfinclim)
  attr(mon_tab, "reference") <- c(yiniclim, yfinclim)

  if (isTRUE(save_clim)) {
    saveRDS(day_tab, paste0(name, "_DAYCLIM_CW.rds"))
    utils::write.csv(day_tab, paste0(name, "_DAYCLIM_CW.csv"), row.names = FALSE)
    saveRDS(mon_tab, paste0(name, "_MONCLIM_CW.rds"))
    utils::write.csv(mon_tab, paste0(name, "_MONCLIM_CW.csv"), row.names = FALSE)
  }

  list(MONCLIM = mon_tab, DAYCLIM = day_tab)
}
