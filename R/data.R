#' Firenze Peretola daily weather 1979-2015
#'
#' Daily weather data of the Firenze Peretola station (WMO 16170) from the
#' NOAA Global Surface Summary of the Day (GSOD), 1 January 1979 -
#' 31 December 2015 (13514 days). The same series is shipped with
#' 'rHeatWave'.
#'
#' @format A data.frame with 13514 rows and 9 columns:
#' \describe{
#'   \item{date}{date (YYYY-MM-DD, factor)}
#'   \item{tmed}{mean air temperature (degrees C)}
#'   \item{tmax}{maximum air temperature (degrees C)}
#'   \item{tmin}{minimum air temperature (degrees C)}
#'   \item{rhum}{mean relative humidity (percent)}
#'   \item{vmax}{maximum sustained wind speed}
#'   \item{vmed}{mean wind speed (m/s)}
#'   \item{prec}{precipitation (mm)}
#'   \item{slp}{sea level pressure (hPa)}
#' }
#' @source \url{https://www.ncei.noaa.gov/access/metadata/landing-page/bin/iso?id=gov.noaa.ncdc:C00516}
#' @keywords datasets
"firenze_peretola_gsod_1979_2015"
