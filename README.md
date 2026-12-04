# rColdWave <img src="man/figures/logo.png" align="right" height="139" alt="rColdWave logo" />

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24795669.svg)](https://doi.org/10.5281/zenodo.24795669)

R package to detect and classify **cold days** and **cold waves** (cold spells)
in a generic daily meteorological time series. It is the cold-side companion
of [rHeatWave](https://github.com/alfcrisci/rHeatWave).

Thresholds are station-specific low percentiles (P10, P5, P2 by default) of a
reference climatology, computed day by day on a moving window or month by
month.

## Installation

```r
# from a local folder
install.packages("C:/aaa_software/rColdWave", repos = NULL, type = "source")
# or, with devtools
devtools::install("C:/aaa_software/rColdWave")
```

## Input data

A daily `data.frame` with columns:

| column | meaning                         |
|--------|---------------------------------|
| `date` | date (YYYY-MM-DD)               |
| `tmin` | minimum air temperature (°C)    |
| `tmax` | maximum air temperature (°C)    |
| `tmed` | mean air temperature (°C)       |
| `vmed` | mean wind speed (m/s), optional, needed for wind chill |

## Workflow

```r
library(rColdWave)
fp <- firenze_peretola_gsod_1979_2015

# 1. climatological thresholds (reference 1981-2010)
clim <- create_clim_param_CW(fp, yiniclim = 1981, yfinclim = 2010,
                             PT = c(10, 5, 2), window_days = 15)

# 2. critical days and cold-wave days (tmin <= P10 for >= 3 days, Nov-Mar)
cw <- calculate_CWdays(fp, clim, method = "TMIN", P_intensity = 10,
                       duration = 3, months = c(11, 12, 1, 2, 3))

# 3. events and seasonal statistics
ev <- cold_wave_events(cw)
head(ev[order(-ev$severity), ])
cw_season_summary(cw)

# 4. plot one winter
plot_cold_season(cw, "1984/1985")

# ETCCDI Cold Spell Duration Index
csdi(fp)
```

### Methods in `calculate_CWdays()`

| method    | critical day when                                   |
|-----------|-----------------------------------------------------|
| `TMIN`    | tmin ≤ Tmin percentile (default)                    |
| `TMAX`    | tmax ≤ Tmax percentile                              |
| `TMED`    | tmed ≤ Tmed percentile                              |
| `WCI`     | wind chill (tmin, vmed) ≤ WCmin percentile          |
| `TMINMAX` | tmin and tmax both ≤ their percentiles              |

A cold-wave day is every day inside a run of at least `duration` consecutive
critical days. Gaps in the dates always interrupt a cold wave.

Event severity is the sum of the daily deficits below the threshold
(degree-days); `max_intensity` is the largest single-day deficit.

## Functions

- `create_clim_param_CW()` – daily and monthly percentile thresholds
- `calculate_CWdays()` – critical days, cold-wave days, event ids
- `cold_wave_events()` – one row per cold wave
- `cw_season_summary()` – statistics per cold season (July–June)
- `csdi()` – ETCCDI Cold Spell Duration Index
- `wind_chill()` – wind chill temperature (JAG/TI 2001)
- `plot_cold_season()` – plot of a winter
- `cold_season()` – season label (`"1984/1985"`)

## License

GPL-3. See the [LICENSE](LICENSE) file.
