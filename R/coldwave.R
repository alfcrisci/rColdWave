#' Classify cold days and cold-wave days
#'
#' A day is \emph{critical} (cold) when the chosen variable is at or below the
#' climatological percentile threshold of that calendar day (or month).
#' A \emph{cold-wave day} is every day belonging to a run of at least
#' \code{duration} consecutive critical days.
#'
#' Available methods:
#' \describe{
#'   \item{TMIN}{minimum temperature <= Tmin percentile (default).}
#'   \item{TMAX}{maximum temperature <= Tmax percentile ("ice/cold days").}
#'   \item{TMED}{mean temperature <= Tmed percentile.}
#'   \item{WCI}{wind chill computed on tmin and vmed <= WCmin percentile.}
#'   \item{TMINMAX}{both tmin and tmax at or below their percentiles
#'     (cold persisting through the whole day). Value and threshold
#'     reported refer to tmin.}
#' }
#'
#' Missing dates are filled with \code{NA}: a gap in the series always
#' interrupts a cold wave.
#'
#' @param data data.frame Daily series with columns \code{date}, \code{tmin},
#'   \code{tmax}, \code{tmed} and (for method \code{"WCI"}) \code{vmed} in m/s.
#' @param clim_array Output of \code{\link{create_clim_param_CW}} or one of its
#'   data.frames (\code{DAYCLIM} or \code{MONCLIM}).
#' @param method character One of \code{"TMIN"}, \code{"TMAX"},
#'   \code{"TMED"}, \code{"WCI"}, \code{"TMINMAX"}. Default \code{"TMIN"}.
#' @param P_intensity numeric Percentile used as threshold. Must be present in
#'   the climatology. Default 10.
#' @param duration integer Minimum number of consecutive critical days that
#'   makes a cold wave. Default 3.
#' @param time_reference character \code{"DAY"} (daily climatology, default)
#'   or \code{"MON"} (monthly climatology).
#' @param months numeric Months in which critical days are searched. Default
#'   \code{c(11, 12, 1, 2, 3)} (November-March). \code{NULL} uses all months.
#' @return A data.frame with columns \code{date}, \code{mese},
#'   \code{yday365}, \code{value}, \code{threshold}, \code{anomaly}
#'   (value - threshold), \code{CritDay} (0/1), \code{CWDay} (0/1) and
#'   \code{CWEvent} (event id, 0 outside cold waves).
#' @examples
#' fp <- firenze_peretola_gsod_1979_2015
#' clim <- create_clim_param_CW(fp, yiniclim = 1981, yfinclim = 2010)
#' cw <- calculate_CWdays(fp, clim, method = "TMIN",
#'                        P_intensity = 10, duration = 3)
#' table(format(cw$date[cw$CWDay == 1], "\%Y"))
#' @export
calculate_CWdays <- function(data,
                             clim_array,
                             method = c("TMIN", "TMAX", "TMED", "WCI", "TMINMAX"),
                             P_intensity = 10,
                             duration = 3,
                             time_reference = c("DAY", "MON"),
                             months = c(11, 12, 1, 2, 3)) {
  method <- match.arg(method)
  time_reference <- match.arg(time_reference)
  if (!is.numeric(duration) || duration < 1) stop("`duration` must be >= 1.", call. = FALSE)

  needed <- switch(method,
                   TMIN = "tmin", TMAX = "tmax", TMED = "tmed",
                   WCI = c("tmin", "vmed"), TMINMAX = c("tmin", "tmax"))
  check_daily_df(data, needed)

  clim <- clim_array
  if (is.list(clim) && !is.data.frame(clim)) {
    clim <- clim[[if (time_reference == "DAY") "DAYCLIM" else "MONCLIM"]]
  }
  if (!is.data.frame(clim)) stop("Invalid `clim_array`.", call. = FALSE)
  n_exp <- if (time_reference == "DAY") 365 else 12
  if (nrow(clim) != n_exp) {
    stop("A valid ", if (n_exp == 365) "daily (365 rows)" else "monthly (12 rows)",
         " climatology is needed!", call. = FALSE)
  }

  # Complete daily calendar ---------------------------------------------------
  data$date <- as.Date(data$date)
  data <- data[order(data$date), , drop = FALSE]
  if (anyDuplicated(data$date)) stop("Duplicated dates in `data`.", call. = FALSE)
  full <- data.frame(date = seq(min(data$date), max(data$date), by = "day"))
  df <- merge(full, data, by = "date", all.x = TRUE, sort = TRUE)

  df$mese <- as.numeric(format(df$date, "%m"))
  df$yday365 <- yday365(df$date)
  if (method == "WCI") df$wcmin <- wind_chill(df$tmin, df$vmed)

  key <- if (time_reference == "DAY") df$yday365 else df$mese
  suffix <- paste0("_P", P_intensity, "_", time_reference)

  get_thr <- function(var) {
    col <- paste0(clim_prefix(var), suffix)
    if (!col %in% names(clim)) {
      stop("Column ", col, " not found in the climatology: check `P_intensity` ",
           "and that wind data were available when the climatology was built.",
           call. = FALSE)
    }
    clim[[col]][key]
  }

  if (method == "TMINMAX") {
    thr_n <- get_thr("tmin")
    thr_x <- get_thr("tmax")
    crit <- df$tmin <= thr_n & df$tmax <= thr_x
    value <- df$tmin
    thr <- thr_n
  } else {
    var <- method_variable(method)
    thr <- get_thr(var)
    value <- df[[var]]
    crit <- value <= thr
  }

  crit[is.na(crit)] <- FALSE
  if (!is.null(months)) crit[!(df$mese %in% months)] <- FALSE

  cw <- runs_at_least(crit, duration)

  res <- data.frame(date = df$date,
                    mese = df$mese,
                    yday365 = df$yday365,
                    value = value,
                    threshold = thr,
                    anomaly = round(value - thr, 2),
                    CritDay = as.integer(crit),
                    CWDay = as.integer(cw),
                    CWEvent = run_ids(cw))
  attr(res, "method") <- method
  attr(res, "P_intensity") <- P_intensity
  attr(res, "duration") <- duration
  res
}

#' Summarise cold-wave events
#'
#' Builds one row per cold wave from the output of
#' \code{\link{calculate_CWdays}}.
#'
#' @param cw data.frame Output of \code{\link{calculate_CWdays}}.
#' @return A data.frame with \code{event}, \code{start}, \code{end},
#'   \code{duration} (days), \code{min_value}, \code{mean_value},
#'   \code{mean_threshold}, \code{max_intensity} (largest deficit below the
#'   threshold, degrees C) and \code{severity} (sum of the deficits, degree-days
#'   below threshold), \code{season} (cold season label, e.g. "1984/1985",
#'   where December belongs to the following winter).
#' @examples
#' fp <- firenze_peretola_gsod_1979_2015
#' clim <- create_clim_param_CW(fp)
#' cw <- calculate_CWdays(fp, clim)
#' ev <- cold_wave_events(cw)
#' head(ev[order(-ev$severity), ])
#' @export
cold_wave_events <- function(cw) {
  if (!all(c("date", "value", "threshold", "CWEvent") %in% names(cw))) {
    stop("`cw` must be the output of calculate_CWdays().", call. = FALSE)
  }
  ev <- cw[cw$CWEvent > 0, , drop = FALSE]
  empty <- data.frame(event = integer(0), start = as.Date(character(0)),
                      end = as.Date(character(0)), duration = integer(0),
                      min_value = numeric(0), mean_value = numeric(0),
                      mean_threshold = numeric(0), max_intensity = numeric(0),
                      severity = numeric(0), season = character(0))
  if (nrow(ev) == 0) return(empty)

  deficit <- pmax(ev$threshold - ev$value, 0)
  out <- do.call(rbind, lapply(split(seq_len(nrow(ev)), ev$CWEvent), function(i) {
    data.frame(event = ev$CWEvent[i[1]],
               start = min(ev$date[i]),
               end = max(ev$date[i]),
               duration = length(i),
               min_value = min(ev$value[i], na.rm = TRUE),
               mean_value = round(mean(ev$value[i], na.rm = TRUE), 2),
               mean_threshold = round(mean(ev$threshold[i], na.rm = TRUE), 2),
               max_intensity = round(max(deficit[i], na.rm = TRUE), 2),
               severity = round(sum(deficit[i], na.rm = TRUE), 2))
  }))
  out$season <- cold_season(out$start)
  rownames(out) <- NULL
  out
}

#' Cold-season label
#'
#' Assigns each date to a cold season running from July to June, labelled
#' "YYYY/YYYY+1" (e.g. 15 December 1984 and 10 January 1985 both belong to
#' "1984/1985").
#'
#' @param date Date vector.
#' @return character vector.
#' @examples
#' cold_season(as.Date(c("1984-12-15", "1985-01-10", "1985-07-01")))
#' @export
cold_season <- function(date) {
  date <- as.Date(date)
  y <- as.numeric(format(date, "%Y"))
  m <- as.numeric(format(date, "%m"))
  y0 <- ifelse(m >= 7, y, y - 1)
  paste0(y0, "/", y0 + 1)
}

#' Seasonal cold-wave statistics
#'
#' Aggregates the cold-wave classification by cold season (July-June).
#'
#' @param cw data.frame Output of \code{\link{calculate_CWdays}}.
#' @return A data.frame with \code{season}, \code{n_critical} (critical days),
#'   \code{n_cwdays} (cold-wave days), \code{n_events}, \code{max_duration},
#'   \code{severity} (degree-days below threshold during cold waves).
#' @examples
#' fp <- firenze_peretola_gsod_1979_2015
#' clim <- create_clim_param_CW(fp)
#' cw <- calculate_CWdays(fp, clim)
#' cw_season_summary(cw)
#' @export
cw_season_summary <- function(cw) {
  cw$season <- cold_season(cw$date)
  ev <- cold_wave_events(cw)
  seasons <- sort(unique(cw$season))
  out <- data.frame(
    season = seasons,
    n_critical = as.integer(tapply(cw$CritDay, cw$season, sum)[seasons]),
    n_cwdays = as.integer(tapply(cw$CWDay, cw$season, sum)[seasons]),
    stringsAsFactors = FALSE
  )
  out$n_events <- vapply(seasons, function(s) sum(ev$season == s), integer(1))
  out$max_duration <- vapply(seasons, function(s) {
    d <- ev$duration[ev$season == s]
    if (length(d)) as.integer(max(d)) else 0L
  }, integer(1))
  out$severity <- vapply(seasons, function(s) sum(ev$severity[ev$season == s]),
                         numeric(1))
  rownames(out) <- NULL
  out
}
