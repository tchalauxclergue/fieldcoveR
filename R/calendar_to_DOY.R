#' Convert calendar date(s) to Day of Year (DOY)
#'
#' @param date A character vector of one or more dates to convert.
#' @param year A single integer specifying the year. Used to resolve leap years
#'   correctly.
#' @param format A single character string specifying the input date format.
#'   Defaults to `"%d-%b"` (e.g., `"01-Jul"`). See [base::strptime()] for
#'   format tokens.
#'
#' @return An integer vector of DOY values (1-365, or 1-366 in a leap year),
#'   the same length as `date`.
#'
#' @examples
#' # Single date
#' calendar.to.DOY(
#'   date = "01-Jul",
#'   year = 2024
#' )
#' ## Returns 101 (2024 is a leap year)
#'
#' # different format
#' calendar.to.DOY(
#'   date = "10/04",
#'   year = 2023,
#'   format = "%d/%m"
#' )
#' ## Returns 180
#'
#' # Vector of dates
#' calendar.to.DOY(
#'   date   = c("01-Jan", "01-Apr", "01-Jul", "01-Oct"),
#'   year   = 2023,
#'   format = "%d-%b"
#' )
#'
#' @seealso [base::strptime()], [base::as.Date()]
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
calendar.to.DOY <- function(
    date,
    year,
    format = "%d-%b"
){

  # --- Input validation ---

  if (!is.character(date) || length(date) < 1) {
    stop("`date` must be a character vector of length >= 1.")
  }

  if (!is.numeric(year) || length(year) != 1 || year != as.integer(year)) {
    stop("`year` must be a single integer value.")
  }

  if (!is.character(format) || length(format) != 1) {
    stop("`format` must be a single character string.")
  }

  # --- Conversion ---

  # Append the year to the date string to allow unambiguous parsing
  dates.with.year  <- sprintf("%s %d", date, year)
  format.with.year <- sprintf("%s %%Y", format)

  parsed.dates <- strptime(dates.with.year, format = format.with.year)

  # --- NA check ---
  failed <- is.na(parsed.dates)

  if (any(failed)) {
    warning(
      "Failed to parse the following date(s) using `format` = \"", format, "\":\n",
      paste0("  - \"", date[failed], "\"", collapse = "\n"),
      "\nPlease check that all date strings match the specified date format."
    )
  }

  # --- DOY extraction ---
  doy <- as.integer(parsed.dates$yday) + 1L

  return(doy)
}
