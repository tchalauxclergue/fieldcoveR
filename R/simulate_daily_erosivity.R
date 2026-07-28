#' Simulate a Synthetic Daily Rainfall Erosivity Series
#'
#' Generates a synthetic daily erosivity series for \code{year}: each day
#' independently has a rain/no-rain outcome (probability \code{p.rain},
#' optionally varying seasonally around \code{peak.doy}), and rain days draw
#' an erosivity value from a Gamma distribution. Intended for testing and
#' examples, not as a substitute for observed/modelled erosivity data.
#'
#' @param year Single numeric. Year to simulate.
#' @param p.rain Single numeric in [0, 1]. Baseline daily probability of rain
#'   (default \code{0.35}).
#' @param shape Single positive numeric. Shape parameter of the Gamma
#'   distribution used for rain-day erosivity (default \code{0.8}).
#' @param scale Single positive numeric. Scale parameter of the Gamma
#'   distribution used for rain-day erosivity (default \code{15}).
#' @param seasonal Logical. If \code{TRUE} (default), \code{p.rain} varies
#'   seasonally (cosine curve peaking at \code{peak.doy}); if \code{FALSE},
#'   \code{p.rain} is constant across the year.
#' @param peak.doy Single numeric. Day-of-year where rain probability peaks,
#'   used only if \code{seasonal = TRUE} (default \code{200}).
#' @param seasonal.amplitude Single numeric in [0, 1]. Relative amplitude of
#'   the seasonal variation in rain probability, used only if
#'   \code{seasonal = TRUE} (default \code{0.6}).
#' @param round.digits Integer or \code{NULL}. Decimal places to round
#'   erosivity values to; \code{NULL} disables rounding (default \code{1}).
#' @param seed Integer or \code{NULL}. If supplied, passed to
#'   \code{\link[base]{set.seed}} for reproducibility (default \code{NULL}).
#'
#' @return Named numeric vector of daily erosivity values (0 on non-rain
#'   days), one per day of \code{year}, named with the corresponding date
#'   (\code{"\%Y-\%m-\%d"}).
#'
#' @examples
#' erosivity <- simulate.daily.erosivity(year = 2024, seed = 1)
#' head(erosivity)
#'
#' @author Thomas Chalaux-Clergue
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
