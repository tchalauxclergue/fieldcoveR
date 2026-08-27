#' Aggregate a daily series to a coarser temporal resolution
#'
#' Groups a full-year daily vector \code{x} into periods of the requested
#' \code{resolution} (e.g. weeks, months) and aggregates each period with
#' \code{FUN}.
#'
#' @param x Numeric vector of daily values, one entry per day of \code{year}
#'   (length must equal the number of days in \code{year}).
#' @param year Single numeric. Year that \code{x} spans (determines the
#'   expected length and leap-year handling).
#' @param resolution Character. Target temporal resolution, one of
#'   \code{"day"}, \code{"week"}, \code{"2-week"}, \code{"month"},
#'   \code{"2-month"}, \code{"4-month"}, \code{"6-month"}, or \code{"year"}.
#'   Matched via \code{match.arg()}.
#' @param FUN Function used to aggregate values within each period (default
#'   \code{mean}).
#' @param round.digits Integer. Decimal places to round aggregated values to
#'   (default \code{2}).
#' @param na.rp Logical. If \code{TRUE} (default), \code{NA} values in
#'   \code{x} are replaced with \code{0} before aggregating.
#' @param return.vec Logical. If \code{TRUE} (default), returns a named
#'   numeric vector; if \code{FALSE}, returns a data.frame with period
#'   boundaries.
#'
#' @return
#'   If \code{return.vec = TRUE}: a named numeric vector of aggregated values,
#'   one per period, in chronological order.
#'
#'   If \code{return.vec = FALSE}: a data.frame with columns \code{period},
#'   \code{start.DOY}, \code{end.DOY} and \code{value}.
#'
#' @seealso \code{\link{period.labeller}}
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

  group <- fieldcoveR::period.labeller(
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
