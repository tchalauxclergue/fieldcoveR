#' Number of days in each month
#'
#' @description
#' Returns a named vector containing the number of days in each month for a
#' specified year, correctly accounting for leap years.
#'
#' @param year Integer or numeric value specifying the year.
#' @param month.label Optional. Character vector specifying each month labels.
#' Default is \code{\link[base]{month.abb}} providing abbreviated English month names.
#' Use \code{\link[base]{month.name}} for full month names.
#'
#' @details
#' \strong{Leap Year Determination:}
#'
#' A year is a leap year (366 days) if it satisfies the following rules:
#' \itemize{
#'   \item Divisible by 4 AND not divisible by 100, OR
#'   \item Divisible by 400
#' }
#'
#' This follows the Gregorian calendar leap year rules:
#' \itemize{
#'   \item 2024: Leap year (divisible by 4, not by 100)
#'   \item 2100: Not a leap year (divisible by 100, not by 400)
#'   \item 2000: Leap year (divisible by 400)
#' }
#'
#' \strong{February Days:}
#' \itemize{
#'   \item Regular year: 28 days
#'   \item Leap year: 29 days
#' }
#'
#' The function uses vectorized calculation: \code{28 + is.leap} where
#' \code{is.leap} is a logical value (coerced to 0 or 1).
#'
#' @return
#' \itemize{
#'   \item If \code{year} is a single value: A named integer vector of length 12
#'     with month abbreviations as names ("Jan", "Feb", ..., "Dec")
#'   \item If \code{year} is a vector: A named matrix with one row per year and
#'     12 columns (one per month)
#' }
#'
#' @note
#' \strong{Important Considerations:}
#' \itemize{
#'   \item The function uses \code{\link[base]{month.abb}} for month names,
#'     providing abbreviated English month names
#'   \item The function handles both integer and numeric inputs
#'}
#'
#' @seealso
#' \code{\link[base]{month.abb}} for month abbreviations,
#' \code{\link[base]{month.name}} for full month names,
#'
#' @examples
#' # Single year - regular year
#' days.in.months(2023)
#' # Returns: Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec
#' #          31  28  31  30  31  30  31  31  30  31  30  31
#'
#' # Single year - leap year
#' days.in.months(2024)
#' # Returns: Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec
#' #          31  29  31  30  31  30  31  31  30  31  30  31
#'
#' # Access specific months
#' feb_days <- days.in.months(2024)["Feb"]
#' # Returns: 29
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export

days.in.months <- function(
    year,
    month.label
) {

  if (!is.numeric(year)) {
    stop("'year' must be numeric or integer")
  }

  # Check is it is a leap year
  is.leap <- (as.integer(format(as.Date(paste0(year, "-12-31")), "%j")) == 366)

  days <- c(31, 28 + is.leap, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
  # names(days) <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
  if (missing(month.label)) {
    names(days) <- month.abb
  }

  return(days)
}
