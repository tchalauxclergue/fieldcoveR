#' Calculate duration between two dates
#'
#' @description
#' Computes the time duration between two dates provided as character strings.
#' Automatically detects date formats and handles both short formats (without year)
#' and long formats (with year). For short formats, intelligently infers years
#' to handle year transitions.
#'
#' @param date.start A character string representing the start date.
#' @param date.end A character string representing the end date.
#' @param units A character string specifying the time units for the duration.
#'   Options include \code{"secs"}, \code{"mins"}, \code{"hours"}, \code{"days"}
#'   (default), \code{"weeks"}. See \code{\link[base]{difftime}} for all options.
#' @param inclusive Logical. If \code{TRUE}, both start and end dates are
#'   included in the duration count (adds 1 to the result). Default is \code{FALSE}.
#' @param year.end Optional. An integer specifying the year to use for short date
#'   formats (dates without year). If not provided, the current year is used.
#'   Only applicable when dates are in short format.
#' @param forced.format Optional. A character vector indicating the date format to
#'   bypass format research by \code{\link[CoveR]{date.format.finder}}.
#'   Format specifications should follow \code{\link[base]{strptime}} conventions.
#' @param short.format Optional. A character vector of additional short
#'   date formats (without year) to test beyond the default formats.
#'   Format specifications should follow \code{\link[base]{strptime}} conventions.
#'   Passed to \code{\link[CoveR]{date.format.finder}}.
#' @param long.format Optional. A character vector of additional long
#'   date formats (with year) to test beyond the default formats.
#'   Format specifications should follow \code{\link[base]{strptime}} conventions.
#'   Passed to \code{\link[CoveR]{date.format.finder}}.
#'
#' @details
#' \strong{Format Detection:}
#'
#' The function uses \code{\link[CoveR]{date.format.finder}} to automatically
#' detect date formats. Both \code{date.start} and \code{date.end} must use
#' the same format.
#'
#' \strong{Short Format Handling:}
#'
#' When dates are provided without years (short format):
#' \itemize{
#'   \item If \code{year.end} is not specified, the current year is used
#'   \item The function intelligently handles year transitions: if the parsed
#'     start date is after the end date, it assumes the start date belongs to
#'     the previous year
#'   \item Example: from "15/12" to "10/01" with \code{year.end=2025} will calculate
#'     from 15/12/2024 to 10/01/2025
#' }
#'
#' \strong{Inclusive Calculation:}
#'
#' When \code{inclusive = TRUE}, the duration includes both boundary dates.
#' For example, from 2025-01-01 to 2025-01-03:
#' \itemize{
#'   \item \code{inclusive = FALSE}: 2 days (default behavior)
#'   \item \code{inclusive = TRUE}: 3 days (counts all three dates)
#' }
#'
#' @return
#' A numeric value representing the duration between the two dates in the
#' specified units. Returns an integer for \code{units = "days"}, \code{"weeks"},
#' etc., or a decimal for fractional units.
#'
#' @section Errors:
#' The function stops with an error if:
#' \itemize{
#'   \item \code{date.start} format is not recognized
#'   \item \code{date.end} format is not recognized
#'   \item The two dates use different formats
#' }
#'
#' @note
#' \itemize{
#'   \item Both dates must use the same format (same separator and structure)
#'   \item For short formats without specified \code{year.end}, the current system
#'     year is used, which may lead to unexpected results for historical data
#'   \item The function assumes the format detected by \code{date.format.finder}
#'     is consistent across both dates
#' }
#'
#' @seealso
#' \code{\link[CoveR]{date.format.finder}} for date format detection,
#' \code{\link[base]{difftime}} for time difference calculation,
#' \code{\link[base]{strptime}} for date parsing
#'
#' @examples
#' # Basic usage with long format (includes year)
#' duration("2025-01-01", "2025-01-10")
#' # Returns: 9
#'
#' # Inclusive counting
#' duration("2025-01-01", "2025-01-10", inclusive = TRUE)
#' # Returns: 10
#'
#' # Short format with current year
#' duration("01/01", "10/01")
#' # Returns: 9 (using current year)
#'
#' # Short format with specified year
#' duration("01/01", "10/01", year.end = 2025)
#' # Returns: 9 (from 01/01/2025 to 10/01/2025)
#'
#' # Year transition handling (short format)
#' duration("15/12", "10/01", year.end = 2025)
#' # Returns: 26 (from 15/12/2024 to 10/01/2025)
#'
#' # Different time units
#' duration("2025-01-01", "2025-01-10", units = "weeks")
#' # Returns: 1.285714
#'
#' duration("2025-01-01 00:00:00", "2025-01-01 12:00:00", units = "hours")
#' # Returns: 12
#'
#' # With custom formats
#' duration("01Jan2025", "10Jan2025",
#'          long.format = c("%d%b%Y"))
#' # Returns: 9
#'
#' \dontrun{
#' # Error: different formats
#' duration("01/01/2025", "10-01-2025")
#' # Error: format not recognized
#' duration("invalid", "2025-01-10")
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
duration <- function(
    date.start,
    date.end,
    units = "days",
    inclusive = FALSE,
    year.end,
    forced.format,
    short.format,
    long.format
) {

  # Input validation
  if (!is.character(date.start) || length(date.start) != 1) {
    stop("'date.start' must be a single character string")
  }
  if (!is.character(date.end) || length(date.end) != 1) {
    stop("'date.end' must be a single character string")
  }
  if (!is.logical(inclusive) || length(inclusive) != 1) {
    stop("'inclusive' must be a single logical value (TRUE or FALSE)")
  }

  # Detect date formats
  format.start <- CoveR::date.format.finder(
    date = date.start,
    forced.format = forced.format,
    add.short.formats = short.format,
    add.long.formats = long.format
  )
  format.end <- CoveR::date.format.finder(
    date = date.end,
    forced.format = forced.format,
    add.short.formats = short.format,
    add.long.formats = long.format
  )

  # Check format recognition
  if (is.null(format.start)) {
    stop(sprintf(
      "The 'date.start' format is not recognised (date.start = '%s'). Please use a supported date format.",
      date.start
    ))
  }

  if (is.null(format.end)) {
    stop(sprintf(
      "The 'date.end' format is not recognised (date.end = '%s'). Please use a supported date format.",
      date.end
    ))
  }

  # Check format consistency
  if (format.start$format != format.end$format) {
    stop(sprintf(
      "Date formats must match. date.start uses '%s' but date.end uses '%s'.",
      format.start$format, format.end$format
    ))
  }

  format <- format.start


  # Handle short format (without year)
  if (format$type == "short") {

    # Use current year if not specified
    if (is.null(year.end)) {
      year.end <- as.integer(format(Sys.Date(), "%Y"))
      message(sprintf("Using current year (%d) for short date format", year.end))
    }

    # Construct full dates
    full.end <- paste(date.end, year.end, sep = format$separator)
    full.start <- paste(date.start, year.end, sep = format$separator)

    format.string <- paste(format$format, "%Y", sep = format$separator)

    # Parse dates
    parsed.start <- base::strptime(full.start, format = format.string)
    parsed.end <- base::strptime(full.end, format = format.string)

    # Handle year transition (start date in previous year)
    if (parsed.end < parsed.start) {
      full.start <- paste(date.start, year.end - 1, sep = format$separator)
      parsed.start <- base::strptime(full.start, format = format.string)
    }

  } else { # Long format (with year)
    parsed.start <- base::strptime(date.start, format = format$format)
    parsed.end <- base::strptime(date.end, format = format$format)
  }

  # Check parsing success
  if (is.na(parsed.start) || is.na(parsed.end)) {
    stop(sprintf(
      "Date parsing failed. Please check date formats and values (date.start = '%s', date.end = '%s' -> parsed.start = '%s', parsed.end = '%s')",
      date.start, date.end, parsed.start, parsed.end
    ))
  }

  # Calculate duration
  duration.val <- as.numeric(as.integer(base::difftime(parsed.end, parsed.start, units = units)))

  # Adjust for inclusive boundaries
  if (inclusive) {
    # Only add 1 for day-based units
    if (units %in% c("days")) {
      duration.val <- duration.val + 1
    } else {
      warning("'inclusive = TRUE' is primarily designed for day-based units")
      duration.val <- duration.val + 1
    }
  }

  return(duration.val)
}
