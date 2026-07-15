#' Generate period labels or period count for a given year and resolution
#'
#' Computes daily period labels, unique (one-per-period) labels, or the
#' total number of periods for a given year and temporal resolution.
#'
#' @param year Integer. A single numeric value giving the year used to
#'   determine the number of days (accounting for leap years) and to build
#'   period labels.
#' @param resolution Character. Temporal resolution used to group days into
#'   periods. One of \code{"day"}, \code{"week"}, \code{"2-week"},
#'   \code{"month"}, \code{"2-month"}, \code{"3-month"}, \code{"4-month"},
#'   \code{"6-month"}, or \code{"year"}. Default is the first value,
#'   \code{"day"}.
#' @param type Character. One of:
#'   \itemize{
#'     \item \code{"label"}: one label per day of the year (length
#'       equal to the number of days in \code{year}).
#'     \item \code{"unique"}: one unique label per period, in
#'       chronological order (length equal to the number of periods).
#'     \item \code{"duration"}: the total number of periods, as a single
#'       numeric value.
#'   }
#'   Default is the first value, \code{"daily label"}.
#'
#' @return
#' \itemize{
#'   \item If \code{type = "daily label"}: a character vector of length
#'     equal to the number of days in \code{year}.
#'   \item If \code{type = "simple label"}: a character vector with one
#'     label per period, in chronological order.
#'   \item If \code{type = "duration"}: a single numeric value equal to
#'     \code{length(period.labeller(year, resolution, "simple label"))}.
#' }
#'
#' @details
#' \code{"duration"} is always computed as the number of unique labels
#' produced by \code{"simple label"}, ensuring perfect consistency between
#' the three \code{type} options: there is no independent formula for the
#' number of periods.
#'
#' Multi-month resolutions (\code{"2-month"}, \code{"3-month"},
#' \code{"4-month"}, \code{"6-month"}) group calendar months into
#' consecutive blocks starting at month 1 (e.g. \code{"2-month"} groups
#' months into Jan-Feb, Mar-Apr, etc.), and label each block with its
#' starting month. \code{"week"} and \code{"2-week"} resolutions group days
#' into blocks of 7 and 14 days respectively, starting from day 1 of the
#' year; the last block of the year is therefore shorter than a full period
#' whenever the year length is not an exact multiple of 7 (or 14) days,
#' which produces one additional (partial) period (e.g. 53 weeks or 27
#' two-week periods instead of 52 or 26 for a 365-day year).
#'
#' @examples
#' \dontrun{
#' period.labeller(2015, resolution = "month", type = "label")
#' period.labeller(2015, resolution = "week", type = "duration")   # 53
#' period.labeller(2015, resolution = "2-week", type = "duration") # 27
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
period.labeller <- function(
    year,
    resolution = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    type       = c("label", "unique", "duration")
){

  # ----- Input validation -----
  resolution <- match.arg(resolution)
  type <- match.arg(type)

  if (length(year) != 1 || !is.numeric(year)) {
    stop("`year` must be a single numeric value.")
  }


  # ----- Calculation -----

  n.days <- as.integer(format(as.Date(sprintf("%d-12-31", year)), "%j"))
  doy.dates <- as.Date(seq_len(n.days) - 1, origin = sprintf("%d-01-01", year))

  month.num <- as.integer(format(doy.dates, "%m"))

  # helper: group months by blocks of `n`, label with the starting month of the block
  block.start.month <- function(m, n) (ceiling(m / n) - 1) * n + 1

  daily.labels <- switch(
    resolution,
    "day"     = seq_len(n.days),
    "week"    = ceiling(seq_len(n.days) / 7),
    "2-week"  = ceiling(seq_len(n.days) / 14),
    "month"   = format(doy.dates, "%Y-%m"),
    "2-month" = paste0(format(doy.dates, "%Y"), "-", block.start.month(month.num, 2)),
    "3-month" = paste0(format(doy.dates, "%Y"), "-", block.start.month(month.num, 3)),
    "4-month" = paste0(format(doy.dates, "%Y"), "-", block.start.month(month.num, 4)),
    "6-month" = paste0(format(doy.dates, "%Y"), "-", block.start.month(month.num, 6)),
    "year"    = rep(1, n.days)
  )

  daily.labels <- as.character(daily.labels)
  simple.labels <- unique(daily.labels)

  result <- switch(
    type,
    "label"    = daily.labels,
    "unique"   = simple.labels,
    "duration" = length(simple.labels)
  )

  return(result)
}
