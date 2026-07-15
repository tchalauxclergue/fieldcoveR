#' Convert Day of Year (DOY) to calendar date(s)
#'
#' @param date A numeric vector of one or more dates to convert.
#' @param year A single integer specifying the year. Used to resolve leap years
#'   correctly.
#' @param to.format A single character string specifying the output date format.
#'   Defaults to `"%d-%b"` (e.g., `"27-Jan"`). See [base::strptime()] for
#'   format tokens.
#'
#' @return An character vector of dates ("10-Apr" in a leap year),
#'   the same length as `date`.
#'
#' @examples
#' # Single date
#' DOY.to.calendar(
#'   date = 101,
#'   year = 2024
#' )
#' ## Returns "10-Apr" (2024 is a leap year)
#'
#' # different format
#' DOY.to.calendar(
#'   date = 100,
#'   year = 1997,
#'   format = "%d/%m/%Y"
#' )
#' ## Returns 180
#'
#' # Vector of dates
#' DOY.to.calendar(
#'   date   = c(1, 91, 182, 274),
#'   year   = 2023,
#'   format = "%d-%b"
#' )
#'
#' @seealso [base::strptime()], [base::as.Date()]
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
DOY.to.calendar <- function(
    date,
    year,
    to.format = "%d-%b"
){

  # --- Input validation ---

  if (!is.numeric(date) || length(date) < 1) {
    stop("`date` must be a numeric vector of length >= 1.")
  }

  if (!is.numeric(year) || length(year) != 1 || year != as.integer(year)) {
    stop("`year` must be a single integer value.")
  }

  if (!is.character(to.format) || length(to.format) != 1) {
    stop("`to.format` must be a single character string.")
  }

  # --- Conversion ---


  # Append the year to the date string to allow unambiguous parsing
  date.origin = paste0(year, "-01-01")

  parsed.dates <- format(as.Date(date - 1L, origin = date.origin), format = to.format)

  # --- NA check ---
  failed <- is.na(parsed.dates)

  if (any(failed)) {
    warning(
      "Failed to parse the following date(s) using `format` = \"", to.format, "\":\n",
      paste0("  - \"", date[failed], "\"", collapse = "\n"),
      "\nPlease check that all date DOY."
    )
  }

  return(parsed.dates)
}
