#' Convert day of year (DOY) to calendar date(s)
#'
#' Converts day-of-year number(s) (1-365/366) back to formatted calendar date
#' strings for a given year.
#'
#' @param date Numeric vector of day-of-year values.
#' @param year Single integer. Year used to resolve the date (matters for
#'   leap years).
#' @param to.format Character. Output date format, as used by
#'   \code{\link[base]{format.Date}} (default \code{"\%d-\%b"}, e.g. \code{"15-Apr"}).
#'
#' @return Character vector of formatted dates, same length as \code{date}.
#'
#' @examples
#' DOY.to.calendar(date = 101, year = 2024)
#' DOY.to.calendar(date = 100, year = 1997, to.format = "%d/%m/%Y")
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
