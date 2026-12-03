#' Cold Spell Duration Index (ETCCDI CSDI)
#'
#' Annual count of days belonging to spells of at least \code{min_length}
#' consecutive days with minimum temperature below the 10th percentile of the
#' reference period, computed on a 5-day window centred on each calendar day
#' (ETCCDI definition).
#'
#' Note: the ETCCDI bootstrap procedure for the in-base years is not applied,
#' so values inside the reference period may be slightly biased.
#'
#' @param data data.frame Daily series with columns \code{date} and \code{tmin}.
#' @param yiniclim numeric First year of the reference period. Default 1981
#'   (ETCCDI uses 1961-1990).
#' @param yfinclim numeric Last year of the reference period. Default 2010.
#' @param pct numeric Percentile threshold. Default 10.
#' @param min_length integer Minimum spell length. Default 6.
#' @param window_days integer Half width of the window. Default 2 (5 days).
#' @param spells_can_span_years logical If \code{FALSE} (default, as in
#'   climdex) a spell is cut at 31 December.
#' @return A data.frame with \code{year} and \code{CSDI} (days).
#' @examples
#' fp <- firenze_peretola_gsod_1979_2015
#' csdi(fp)
#' @export
csdi <- function(data,
                 yiniclim = 1981,
                 yfinclim = 2010,
                 pct = 10,
                 min_length = 6,
                 window_days = 2,
                 spells_can_span_years = FALSE) {
  check_daily_df(data, "tmin")
  d <- data[, c("date", "tmin")]
  d$tmed <- d$tmax <- d$tmin  # placeholders required by the climatology
  clim <- create_clim_param_CW(d, yiniclim = yiniclim, yfinclim = yfinclim,
                               PT = pct, window_days = window_days)$DAYCLIM

  d$date <- as.Date(d$date)
  d <- d[order(d$date), ]
  full <- data.frame(date = seq(min(d$date), max(d$date), by = "day"))
  d <- merge(full, d, by = "date", all.x = TRUE)

  thr <- clim[[paste0("Tmin_P", pct, "_DAY")]][yday365(d$date)]
  below <- d$tmin < thr
  below[is.na(below)] <- FALSE
  year <- as.numeric(format(d$date, "%Y"))

  if (spells_can_span_years) {
    spell <- runs_at_least(below, min_length)
  } else {
    spell <- unlist(lapply(split(below, year), runs_at_least,
                           min_length = min_length), use.names = FALSE)
  }
  out <- data.frame(year = sort(unique(year)),
                    CSDI = as.integer(tapply(spell, year, sum)))
  rownames(out) <- NULL
  out
}
