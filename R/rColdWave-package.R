#' rColdWave: Cold-Wave Day Classifier in R
#'
#' Detects and classifies cold days and cold waves in daily meteorological
#' series using station-specific percentile thresholds.
#'
#' Typical workflow:
#' \enumerate{
#'   \item \code{\link{create_clim_param_CW}}: percentile thresholds from a
#'     reference period;
#'   \item \code{\link{calculate_CWdays}}: critical days and cold-wave days;
#'   \item \code{\link{cold_wave_events}} and \code{\link{cw_season_summary}}:
#'     events and seasonal statistics;
#'   \item \code{\link{plot_cold_season}}: visual check of one winter.
#' }
#' \code{\link{csdi}} gives the ETCCDI Cold Spell Duration Index and
#' \code{\link{wind_chill}} the wind chill temperature.
#'
#' @keywords internal
"_PACKAGE"
