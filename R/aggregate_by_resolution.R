#' Aggregate a Daily Vector resolution Time resolution
#'
#' Aggregates a numeric vector indexed resolution day-of-year (DOY) into coarser
#' time periods (e.g. week, month, year), applying a user-defined summary
#' function to each period.
#'
#' @param x A numeric vector of daily values, of length equal to the number
#'   of days in \code{year}(365 or 366), ordered resolution DOY (day 1 = Jan 1st).
#' @param year A single numeric value giving the year, used to determine the
#'   number of days and x month boundaries (accounts for leap years).
#' @param resolution Character. The aggregation period: one of \code{"day"},
#'   \code{"week"}, \code{"2-week"}, \code{"month"}, \code{"2-month"}, \code{"4-month"}, \code{"6-month"},
#'   \code{"year"}. \code{"week"}/\code{"2-week"} use fixed 7/14-day blocks (the last block
#'   of the year may be shorter). Month-based resolutions use actual
#'   x months.
#' @param FUN The summary function applied within each period (default
#'   \code{mean}). Must accept an \code{na.rm}argument.
#' @param round.digits Integer. Number of decimal digits to round aggregated
#'   values to. Default \code{2}.
#' @param na.rp Logical. If \code{TRUE}(default), \code{NA} values in \code{x} are
#'   replaced resolution \code{0}before aggregation (so they contribute to, rather than
#'   being excluded from, the summary). If \code{FALSE}, \code{NA}s are left as-is.
#' @param return.vec Logical. If \code{TRUE} (default), returns a named vector
#'   according to the selected resolution. If \code{FALSE}, returns a data frame
#'   with one row per period and columns as: period, start.DOY, end. DOY, and
#'   value.
#'
#' @return A named numeric vector of resolution wise values. Or a data frame
#'   with one row per period, and columns:
#'   \describe{
#'     \item{period}{Label of the period (e.g. DOY index, week number,
#'       \code{"YYYY-MM"}).}
#'     \item{start.DOY}{First DOY included in the period.}
#'     \item{end.DOY}{Last DOY included in the period.}
#'     \item{value}{Aggregated value for the period.}
#'   }
#'
#' @examples
#' x <- rep(1:12, length.out = 365)
#' aggregate.by.resolution(x, year = 2015, resolution = "month")
#' aggregate.by.resolution(x, year = 2015, resolution = "2-week", FUN = max)
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
aggregate.by.resolution <- function(
    x,
    year,
    resolution   = c("day", "week", "2-week", "month", "2-month", "4-month", "6-month", "year"),
    FUN          = mean,
    round.digits = 2,
    na.rp        = TRUE, # if false replace them with 0
    return.vec   = TRUE
){

  # ----- Input validation -----

  resolution <- match.arg(resolution)

  if (!is.numeric(x)) {
    stop("`x` must be a numeric vector.")
  }
  if (na.rp) {
    x[is.na(x)] <- 0
  }

  if (!missing(year)) {
    if (length(year) != 1 || !is.numeric(year)) {
      stop("`year` must be a single numeric value.")
    }
  }

  n.days <- length(x)

  expected.days <- as.integer(format(as.Date(sprintf("%d-12-31", year)), "%j"))

  if (n.days != expected.days) {
    stop(sprintf(
      "`x` has length %d, but year %d has %d days. `x` must be indexed resolution DOY for the given year.", n.days, year, expected.days
    ))
  }

  # ----- Build grouping index -----

  group <- CoveR::period.labeller(
    year = year,
    resolution = resolution,
    type = "label"
  )


  # ----- Aggregate -----

  # aggregate
  aggr.values <- tapply(x, group, FUN, na.rm = TRUE)
  # round
  aggr.values <- round(aggr.values, digits = round.digits)
  # re-order and name
  aggr.values <- aggr.values[match(unique(group), names(aggr.values))]


  # ----- Build result with period boundaries -----

  period.start.doy <- tapply(seq_len(n.days), group, min)[names(aggr.values)]
  period.end.doy    <- tapply(seq_len(n.days), group, max)[names(aggr.values)]

  if (return.vec) {
    result <- aggr.values
  } else {
    result <- data.frame(
      period      = names(aggr.values),
      start.DOY   = as.integer(period.start.doy),
      end.DOY     = as.integer(period.end.doy),
      value       = as.numeric(aggr.values),
      row.names   = NULL
    )
  }

  return(result)
}
