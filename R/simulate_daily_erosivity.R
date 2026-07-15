#' Simulate a random daily rainfall erosivity series for a full year
#'
#' @description
#' Generates a synthetic daily time series of rainfall erosivity (EI),
#' suitable for testing functions such as \code{aggregate.by.resolution()}
#' or \code{relative.by.resolution()}. Erosivity is modeled as a
#' zero-inflated process: each day has a probability \code{p.rain} of
#' producing erosivity, and non-zero values are drawn from a Gamma
#' distribution (right-skewed, as is typical of rainfall erosivity).
#'
#' @param year Single numeric value. Determines the number of days
#'   (leap year aware) and is used to build \code{Date} names for the
#'   output vector.
#' @param p.rain Numeric in [0, 1]. Probability that a given day has
#'   non-zero erosivity. Default \code{0.35}.
#' @param shape Positive numeric. Shape parameter of the Gamma distribution
#'   used for non-zero erosivity values. Default \code{0.8} (right-skewed,
#'   many small events, occasional large ones).
#' @param scale Positive numeric. Scale parameter of the Gamma distribution.
#'   Default \code{15}, giving a mean non-zero daily erosivity of
#'   \code{shape * scale}.
#' @param seasonal Logical. If \code{TRUE} (default), applies a seasonal
#'   modulation (sinusoidal) to \code{p.rain} to mimic wet/dry seasons
#'   rather than uniform daily probability throughout the year.
#' @param peak.doy Numeric, day-of-year of maximum rain probability, used
#'   only if \code{seasonal = TRUE}. Default \code{200} (~mid-July,
#'   Northern Hemisphere summer peak — adjust to your context).
#' @param seasonal.amplitude Numeric in [0, 1]. Amplitude of the seasonal
#'   modulation around \code{p.rain} (as a multiplicative factor). Default
#'   \code{0.6}.
#' @param round.digits Integer or \code{NULL}. Number of decimal digits to
#'   round output values to. Default \code{1}. Use \code{NULL} for no
#'   rounding.
#' @param seed Optional single numeric value for
#'   \code{set.seed()}, ensuring reproducibility. Default \code{NULL}
#'   (no seed set).
#'
#' @return A named numeric vector of length 365 (or 366 for leap years),
#'   with names formatted as \code{"YYYY-MM-DD"} and values representing
#'   simulated daily erosivity (non-negative, zero-inflated).
#'
#' @details
#' Day-of-year rain probability, when \code{seasonal = TRUE}, is computed as:
#' \deqn{p_i = p.rain \times (1 + amplitude \times \cos(2\pi (DOY_i - peak.doy)/n.days))}
#' clipped to \eqn{[0, 1]}. This creates a smooth single-peak wet season;
#' for two wet seasons (bimodal), consider running the function twice on
#' two sub-periods and combining, or request a bimodal variant.
#'
#' @examples
#' \dontrun{
#' daily.erosivity <- simulate.daily.erosivity(
#'   year     = 2015,
#'   p.rain   = 0.35,
#'   shape    = 0.8,
#'   scale    = 15,
#'   seasonal = TRUE,
#'   seed     = 123
#' )
#'
#' plot(daily.erosivity, type = "h", main = "Simulated daily erosivity, 2015")
#'
#' monthly.erosivity <- aggregate.by.resolution(
#'   x          = daily.erosivity,
#'   year       = 2015,
#'   resolution = "month",
#'   FUN        = sum
#' )
#' }
#'
#' @export
simulate.daily.erosivity <- function(
    year,
    p.rain              = 0.35,
    shape               = 0.8,
    scale               = 15,
    seasonal            = TRUE,
    peak.doy            = 200,
    seasonal.amplitude  = 0.6,
    round.digits        = 1,
    seed                = NULL
){
  # ---------- Argument validation ----------

  if (missing(year) || length(year) != 1 || !is.numeric(year)) {
    stop("`year` must be a single numeric value.")
  }
  if (!is.numeric(p.rain) || length(p.rain) != 1 || p.rain < 0 || p.rain > 1) {
    stop("`p.rain` must be a single numeric value in [0, 1].")
  }
  if (!is.numeric(shape) || length(shape) != 1 || shape <= 0) {
    stop("`shape` must be a single positive numeric value.")
  }
  if (!is.numeric(scale) || length(scale) != 1 || scale <= 0) {
    stop("`scale` must be a single positive numeric value.")
  }
  if (!is.logical(seasonal) || length(seasonal) != 1) {
    stop("`seasonal` must be a single logical value.")
  }
  if (!is.numeric(seasonal.amplitude) || length(seasonal.amplitude) != 1 ||
      seasonal.amplitude < 0 || seasonal.amplitude > 1) {
    stop("`seasonal.amplitude` must be a single numeric value in [0, 1].")
  }
  if (!is.null(round.digits)) {
    if (!is.numeric(round.digits) || length(round.digits) != 1) {
      stop("`round.digits` must be a single numeric value or NULL.")
    }
  }
  if (!is.null(seed)) {
    if (!is.numeric(seed) || length(seed) != 1) {
      stop("`seed` must be a single numeric value or NULL.")
    }
    set.seed(seed)
  }

  # ---------- Build day sequence ----------

  start.date <- as.Date(sprintf("%d-01-01", year))
  end.date   <- as.Date(sprintf("%d-12-31", year))
  dates      <- seq(start.date, end.date, by = "day")
  n.days     <- length(dates)
  doy        <- seq_len(n.days)

  # ---------- Daily rain probability ----------

  if (seasonal) {
    p.rain.daily <- p.rain * (1 + seasonal.amplitude *
                                cos(2 * pi * (doy - peak.doy) / n.days))
    p.rain.daily <- pmin(pmax(p.rain.daily, 0), 1)
  } else {
    p.rain.daily <- rep(p.rain, n.days)
  }

  # ---------- Simulate rain occurrence and erosivity ----------

  is.rain.day <- runif(n.days) < p.rain.daily

  erosivity <- numeric(n.days)
  n.rain.days <- sum(is.rain.day)

  if (n.rain.days > 0) {
    erosivity[is.rain.day] <- rgamma(n.rain.days, shape = shape, scale = scale)
  }

  if (!is.null(round.digits)) {
    erosivity <- round(erosivity, round.digits)
  }

  names(erosivity) <- format(dates, "%Y-%m-%d")

  return(erosivity)
}
