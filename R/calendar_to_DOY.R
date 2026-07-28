#' Convert Calendar Date(s) to Day of Year (DOY)
#'
#' Converts date strings (e.g. \code{"15-Apr"}) to their day-of-year number
#' (1-366) for a given year.
#'
#' @param date Character vector of dates, formatted according to \code{format}.
#' @param year Single integer. Year used to resolve the date (matters for
#'   leap years and when \code{format} has no year component).
#' @param format Character. Format of \code{date}, as used by
#'   \code{\link[base]{strptime}} (default \code{"\%d-\%b"}, e.g. \code{"15-Apr"}).
#'
#' @return Integer vector of day-of-year values, same length as \code{date}.
#'   Entries that fail to parse are \code{NA}, with a warning listing them.
#'
#' @examples
#' calendar.to.DOY(date = "15-Apr", year = 2024)
#' calendar.to.DOY(date = c("01-Jan", "31-Dec"), year = 2023)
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
