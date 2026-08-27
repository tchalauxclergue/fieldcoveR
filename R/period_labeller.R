#' Label each day of a year by its aggregation period
#'
#' Assigns every day of \code{year} to a period label at the requested
#' temporal \code{resolution} (e.g. which week, month, or 2-month block it
#' falls in). Used to group daily values before aggregation.
#'
#' @param year Single numeric. Year to label.
#' @param resolution Character. Temporal resolution, one of \code{"day"},
#'   \code{"week"}, \code{"2-week"}, \code{"month"}, \code{"2-month"},
#'   \code{"3-month"}, \code{"4-month"}, \code{"6-month"}, or \code{"year"}.
#'   Matched via \code{match.arg()}.
#' @param type Character. What to return: \code{"label"} (default, one label
#'   per day), \code{"unique"} (the distinct labels, in order), or
#'   \code{"duration"} (the number of distinct periods).
#'
#' @return
#'   Depending on \code{type}: a character vector of daily labels
#'   (\code{"label"}), a character vector of unique period labels
#'   (\code{"unique"}), or a single integer count of periods
#'   (\code{"duration"}).
#'
#' @examples
#' period.labeller(year = 2024, resolution = "month", type = "unique")
#' period.labeller(year = 2024, resolution = "week", type = "duration")
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
period.labeller <- function(
    year,
    resolution = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    type       = c("label", "unique", "duration")
){

  # ----- Input validation -----
  resolution <- match.arg(resolution)
  type <- match.arg(type)

  if (length(year) != 1 || !is.numeric(year)) {
    stop("`year` must be a single numeric value.")
  }


  # ----- Calculation -----

  n.days <- as.integer(format(as.Date(sprintf("%d-12-31", year)), "%j"))
  doy.dates <- as.Date(seq_len(n.days) - 1, origin = sprintf("%d-01-01", year))

  month.num <- as.integer(format(doy.dates, "%m"))

  # helper: group months by blocks of `n`, label with the starting month of the block
  block.start.month <- function(m, n) (ceiling(m / n) - 1) * n + 1

  daily.labels <- switch(
    resolution,
    "day"     = seq_len(n.days),
    "week"    = ceiling(seq_len(n.days) / 7),
    "2-week"  = ceiling(seq_len(n.days) / 14),
    "month"   = format(doy.dates, "%Y-%m"),
    "2-month" = paste0(format(doy.dates, "%Y"), "-", block.start.month(month.num, 2)),
    "3-month" = paste0(format(doy.dates, "%Y"), "-", block.start.month(month.num, 3)),
    "4-month" = paste0(format(doy.dates, "%Y"), "-", block.start.month(month.num, 4)),
    "6-month" = paste0(format(doy.dates, "%Y"), "-", block.start.month(month.num, 6)),
    "year"    = rep(1, n.days)
  )

  daily.labels <- as.character(daily.labels)
  simple.labels <- unique(daily.labels)

  result <- switch(
    type,
    "label"    = daily.labels,
    "unique"   = simple.labels,
    "duration" = length(simple.labels)
  )

  return(result)
}
