#' Find date format from a date string
#'
#' @description
#' Identifies the date format of a given date string by testing it against a
#' predefined list of short and long date formats. Returns the matching format,
#' its type (short/long), and the separator used.
#'
#' @param date A character string representing a date to analyze.
#' @param forced.format Optional. A character vector indicating the date format to
#'   bypass format research. Format specifications should follow \code{\link[base]{strptime}} conventions.
#' @param add.short.formats Optional. A character vector of additional short
#'   date formats (without year) to test beyond the default formats.
#'   Format specifications should follow \code{\link[base]{strptime}} conventions.
#' @param add.long.formats Optional. A character vector of additional long
#'   date formats (with year) to test beyond the default formats.
#'   Format specifications should follow \code{\link[base]{strptime}} conventions.
#'
#' @details
#' The function tests the input date against multiple format candidates:
#'
#' \strong{Default Short Formats (no year):}
#' \itemize{
#'   \item Day/Month patterns: \code{"\%d/\%m"}, \code{"\%d-\%m"}, \code{"\%d.\%m"}
#'   \item Day/Abbreviated month: \code{"\%d/\%b"}, \code{"\%d-\%b"}, \code{"\%d.\%b"}
#'   \item Month/Day patterns: \code{"\%m/\%d"}, \code{"\%m-\%d"}, \code{"\%m.\%d"}
#'   \item Abbreviated month/Day: \code{"\%b/\%d"}, \code{"\%b-\%d"}, \code{"\%b.\%d"}
#' }
#'
#' \strong{Default Long Formats (with year):}
#' \itemize{
#'   \item ISO format: \code{"\%Y-\%m-\%d"}
#'   \item Various combinations of day/month/year with separators: \code{/}, \code{-}, \code{.}
#'   \item Formats with abbreviated month names (\code{\%b})
#' }
#'
#' The function returns the \strong{first matching format} found.
#'
#' @return
#' \itemize{
#'   \item If a format is found: A list with three elements:
#'     \enumerate{
#'       \item The matching date format string (character)
#'       \item The format type: \code{"short"} or \code{"long"} (character)
#'       \item The separator(s) used in the format (character vector)
#'     }
#'   \item If no format matches: \code{NULL}
#' }
#'
#' @note
#' \itemize{
#'   \item The function tests formats sequentially and returns the first match.
#'   \item Short formats are tested before long formats.
#'   \item The separator extraction removes all format specifiers (\code{\%X})
#'     and returns unique characters.
#'   \item Consider using named lists for return values in production code for clarity.
#' }
#'
#' @seealso
#' \code{\link[base]{strptime}} for date format specifications,
#' \code{\link[base]{as.Date}} for date conversion
#'
#' @examples
#' # Detect format for a short date
#' date.format.finder("17/11")
#' # Returns: list("%d/%m", "short", "/")
#'
#' # Detect format for a long date
#' date.format.finder("2025-11-17")
#' # Returns: list("%Y-%m-%d", "long", "-")
#'
#' # With abbreviated month
#' date.format.finder("17-Nov-2025")
#' # Returns: list("%d-%b-%Y", "long", "-")
#'
#' # Add custom formats
#' date.format.finder("2025Nov17",
#'                    add.long.formats = c("%Y%b%d"))
#'
#' # No match returns NULL
#' date.format.finder("invalid date")
#' # Returns: NULL
#'
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
date.format.finder <- function(
    date,
    forced.format,
    add.short.formats,
    add.long.formats
) {

  # Candidate formats
  short.formats <- c(
    "%d/%b",    # 17/Nov
    "%d-%b",    # 17-Nov
    "%d.%b",    # 17.Nov
    "%b/%d",    # Nov/17
    "%b-%d",    # Nov-17
    "%b.%d",    # Nov.17
    "%d/%m",    # 17/11
    "%d-%m",    # 17-11
    "%d.%m",    # 17.11
    "%m/%d",    # 11/17
    "%m-%d",    # 11-17
    "%m.%d"     # 11.17
  )
  if (!missing(add.short.formats)) { short.formats <- append(short.formats, add.short.formats) }

  long.formats <- c(
    "%d/%m/%Y", # 2025/11/17
    "%Y-%m-%d", # 2025-11-17
    "%Y.%m.%d", # 2025.11.17
    "%d/%b/%Y", # 2025/Nov/17
    "%Y-%b-%d", # 2025-Nov-17
    "%Y.%b.%d", # 2025.Nov.17
    "%d/%m/%Y", # 17/11/2025
    "%d-%m-%Y", # 17-11-2025
    "%d.%m.%Y", # 17.11.2025
    "%d/%b/%Y", # 17/Nov/2025
    "%d-%b-%Y", # 17-Nov-2025
    "%d.%b.%Y"  # 17.Nov.2025
  )
  if (!missing(add.long.formats)) { long.formats <- append(long.formats, add.long.formats) }

  formats <- c(short.formats, long.formats)


  # Entry validation
  if (!is.character(date) || length(date) != 1) {
    stop("'date' must be a single character string")
  }


  # identify format
  if(!missing(forced.format)){
    the.format <- forced.format # use forced format
  } else {
    for (format in formats) {
      if (!is.na(strptime(date, format = format))) {
        the.format <- format
      }
    }
  }


  # identify the format separator
  cleaned.format <- gsub("%[A-Za-z]", "", the.format)
  sep <- unique(unlist(strsplit(cleaned.format, "")))

  # Return list
  if (the.format %in% short.formats) {
    return(list(
      format = the.format,
      type = "short",
      separator = sep
    ))
  } else if (the.format %in% long.formats) {
    return(list(
      format = the.format,
      type = "long",
      separator = sep
    ))
  } else {
    return(NULL)  # Plus clair que NA pour "pas de résultat"
  }

  return(to.return)
}
