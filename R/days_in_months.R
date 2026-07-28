#' Number of Days in Each Month of a Year
#'
#' Returns the number of days in each of the 12 months of \code{year},
#' accounting for leap years.
#'
#' @param year Numeric. Year to compute month lengths for.
#' @param month.label Optional character or numeric vector of length 12 used
#'   to name the returned values. If missing, names follow \code{month.format}.
#' @param month.format Character. How to name the returned values when
#'   \code{month.label} is not supplied: \code{"text"} (default, e.g.
#'   \code{"Jan"}, \code{"Feb"}, ...) or \code{"num"} (\code{1:12}).
#'
#' @return Named integer vector of length 12, the number of days in each month.
#'
#' @examples
#' days.in.months(year = 2024) # leap year: Feb has 29 days
#' days.in.months(year = 2023, month.format = "num")
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
days.in.months <- function(
    year,
    month.label,
    month.format = "text"
) {

  if (!is.numeric(year)) {
    stop("'year' must be numeric or integer")
  }

  # Check is it is a leap year
  is.leap <- ( as.integer(format(as.Date(paste0(year, "-12-31")), "%j")) == 366 )

  days <- c(31, 28 + is.leap, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)

  if (missing(month.label)) {
    if (month.format == "text") { names(days) <- month.abb }
    if (month.format == "num")  { names(days) <- 1:12 }
  } else {
    names(days) <- month.label
  }

  return(days)
}
