#' Number of days in each month for a given year
#'
#' @param year A numeric or integer value specifying the year. Used to
#'   determine whether the year is a leap year.
#' @param month.label Not yet implemented. Reserved for future use.
#' @param month.format A single character string controlling how months are
#'   named in the output. Either `"text"` (default, e.g., `"Jan"`, `"Feb"`)
#'   or `"num"` (e.g., `1`, `2`).
#'
#' @return A named integer vector of length 12, giving the number of days in
#'   each month. February is set to 29 in leap years.
#'
#' @examples
#' # Text labels (default)
#' days.in.months(year = 2024)
#'
#' # Numeric labels
#' days.in.months(year = 2024, month.format = "num")
#'
#' # Non-leap year
#' days.in.months(year = 2023)
#'
#' @seealso [base::format()], [base::as.Date()]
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
