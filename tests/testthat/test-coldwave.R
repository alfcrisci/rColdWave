# Synthetic series: constant 5 degrees C, with a cold spell in January 2001.
make_series <- function() {
  dates <- seq(as.Date("1991-01-01"), as.Date("2001-12-31"), by = "day")
  set.seed(1)
  x <- 5 + stats::rnorm(length(dates), 0, 1)
  d <- data.frame(date = dates, tmin = x, tmax = x + 8, tmed = x + 4,
                  vmed = 3)
  # January 2001 is mild except for the spell, so no random cold day touches it
  jan <- format(d$date, "%Y-%m") == "2001-01"
  d$tmin[jan] <- 6
  d$tmax[jan] <- 14
  d$tmed[jan] <- 10
  spell <- d$date >= as.Date("2001-01-10") & d$date <= as.Date("2001-01-14")
  d$tmin[spell] <- -10
  d$tmax[spell] <- -2
  d$tmed[spell] <- -6
  d
}

test_that("wind_chill follows the JAG/TI formula", {
  expect_equal(wind_chill(-10, 20, units = "kmh", digits = 1), -17.9)
  expect_equal(wind_chill(15, 10), 15)        # too warm: unchanged
  expect_equal(wind_chill(0, 1), 0)           # 3.6 km/h: too calm
  expect_true(is.na(wind_chill(NA, 5)))
})

test_that("yday365 maps leap years to a 365-day calendar", {
  expect_equal(rColdWave:::yday365(as.Date("2000-02-29")), 59)
  expect_equal(rColdWave:::yday365(as.Date("2000-12-31")), 365)
  expect_equal(rColdWave:::yday365(as.Date("2001-03-01")), 60)
})

test_that("climatology has the expected shape and names", {
  clim <- create_clim_param_CW(make_series(), yiniclim = 1991, yfinclim = 2000)
  expect_equal(nrow(clim$DAYCLIM), 365)
  expect_equal(nrow(clim$MONCLIM), 12)
  expect_true(all(c("Tmin_P10_DAY", "Tmin_P50_DAY", "Tmax_P2_DAY",
                    "WCmin_P10_DAY") %in% names(clim$DAYCLIM)))
  expect_true(all(clim$DAYCLIM$Tmin_P2_DAY <= clim$DAYCLIM$Tmin_P10_DAY))
  expect_error(create_clim_param_CW(make_series(), yiniclim = 1981),
               "not fully covered")
})

test_that("the synthetic cold spell is detected as one event", {
  d <- make_series()
  clim <- create_clim_param_CW(d, yiniclim = 1991, yfinclim = 2000)
  for (m in c("TMIN", "TMAX", "TMED", "WCI", "TMINMAX")) {
    cw <- calculate_CWdays(d, clim, method = m, P_intensity = 2, duration = 5)
    in_spell <- cw$date >= as.Date("2001-01-10") & cw$date <= as.Date("2001-01-14")
    expect_true(all(cw$CWDay[in_spell] == 1), info = m)
    ev <- cold_wave_events(cw)
    hit <- ev[ev$start == as.Date("2001-01-10"), ]
    expect_equal(nrow(hit), 1, info = m)
    expect_equal(hit$duration, 5, info = m)
    expect_gt(hit$severity, 0)
  }
})

test_that("duration longer than the spell gives no cold wave in 2001", {
  d <- make_series()
  clim <- create_clim_param_CW(d, yiniclim = 1991, yfinclim = 2000)
  cw <- calculate_CWdays(d, clim, P_intensity = 2, duration = 6)
  expect_equal(sum(cw$CWDay[cw$date >= as.Date("2001-01-01")]), 0)
})

test_that("months filter and gaps interrupt cold waves", {
  d <- make_series()
  clim <- create_clim_param_CW(d, yiniclim = 1991, yfinclim = 2000)
  cw <- calculate_CWdays(d, clim, P_intensity = 2, duration = 5, months = 6:8)
  expect_equal(sum(cw$CWDay[format(cw$date, "%m") == "01"]), 0)

  d2 <- d[d$date != as.Date("2001-01-12"), ]
  cw2 <- calculate_CWdays(d2, clim, P_intensity = 2, duration = 3)
  expect_true(as.Date("2001-01-12") %in% cw2$date)
  expect_equal(cw2$CWDay[cw2$date == as.Date("2001-01-12")], 0)
})

test_that("monthly reference and argument checks work", {
  d <- make_series()
  clim <- create_clim_param_CW(d, yiniclim = 1991, yfinclim = 2000)
  cw <- calculate_CWdays(d, clim, time_reference = "MON", P_intensity = 2,
                         duration = 5)
  expect_equal(nrow(cw), nrow(d))
  expect_error(calculate_CWdays(d, clim, P_intensity = 1), "not found")
  expect_error(calculate_CWdays(d, clim$MONCLIM), "daily")
  expect_error(calculate_CWdays(list(1), clim), "data.frame")
})

test_that("season helpers and CSDI", {
  expect_equal(cold_season(as.Date(c("1984-12-15", "1985-01-10"))),
               c("1984/1985", "1984/1985"))
  d <- make_series()
  d$tmin[d$date >= as.Date("2001-01-10") & d$date <= as.Date("2001-01-17")] <- -10
  cs <- csdi(d, yiniclim = 1991, yfinclim = 2000)
  expect_equal(cs$CSDI[cs$year == 2001], 8)
  clim <- create_clim_param_CW(d, yiniclim = 1991, yfinclim = 2000)
  ss <- cw_season_summary(calculate_CWdays(d, clim, P_intensity = 2))
  expect_true(all(c("season", "n_events", "severity") %in% names(ss)))
})

test_that("the bundled Firenze dataset runs end to end", {
  fp <- firenze_peretola_gsod_1979_2015
  clim <- create_clim_param_CW(fp)
  cw <- calculate_CWdays(fp, clim)
  ev <- cold_wave_events(cw)
  expect_gt(nrow(ev), 0)
  # January 1985 is the coldest winter episode of the period in Tuscany
  expect_true(any(ev$start <= as.Date("1985-01-20") & ev$end >= as.Date("1985-01-01")))
  pdf(NULL)
  on.exit(dev.off())
  expect_silent(plot_cold_season(cw, "1984/1985"))
})
