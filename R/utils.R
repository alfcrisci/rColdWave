# Internal helpers -----------------------------------------------------------

# Day of year on a 365-day calendar: 29 February is mapped to 28 February
# (day 59) and every later day of a leap year is shifted back by one.
yday365 <- function(date) {
  date <- as.Date(date)
  yd <- as.POSIXlt(date)$yday + 1
  leap <- is_leapyear(as.POSIXlt(date)$year + 1900)
  yd[leap & yd >= 60] <- yd[leap & yd >= 60] - 1
  yd
}

is_leapyear <- function(year) {
  ((year %% 4 == 0) & (year %% 100 != 0)) | (year %% 400 == 0)
}

# Circular day-of-year window of +/- half_width days around day `d` (1..365).
doy_window <- function(d, half_width) {
  ((d - 1 + seq(-half_width, half_width)) %% 365) + 1
}

# Mark every element that belongs to a run of TRUE of length >= min_length.
runs_at_least <- function(x, min_length) {
  x[is.na(x)] <- FALSE
  r <- rle(x)
  keep <- r$values & r$lengths >= min_length
  rep(keep, r$lengths)
}

# Sequential event id for runs of TRUE (0 outside events).
run_ids <- function(x) {
  x[is.na(x)] <- FALSE
  starts <- x & !c(FALSE, utils::head(x, -1))
  id <- cumsum(starts)
  id[!x] <- 0L
  as.integer(id)
}

check_daily_df <- function(data, needed) {
  if (!is.data.frame(data)) {
    stop("`data` must be a daily data.frame with columns: ",
         paste(c("date", needed), collapse = ", "), call. = FALSE)
  }
  miss <- setdiff(c("date", needed), names(data))
  if (length(miss) > 0) {
    stop("Missing column(s) in `data`: ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  invisible(TRUE)
}

# Column of `data` that a method is based on.
method_variable <- function(method) {
  switch(method,
         TMIN = "tmin",
         TMAX = "tmax",
         TMED = "tmed",
         WCI  = "wcmin",
         stop("Unknown method: ", method, call. = FALSE))
}

# Prefix of the climatology column for a variable.
clim_prefix <- function(var) {
  c(tmin = "Tmin", tmax = "Tmax", tmed = "Tmed", wcmin = "WCmin")[[var]]
}
