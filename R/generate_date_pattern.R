#' Generate date-pattern labels for a year at a given temporal resolution
#'
#' @description
#' Builds the set of date-pattern strings (e.g. \code{"2018_01"} for January)
#' spanning a full calendar \code{year} at the requested \code{resolution}.
#' Used to generate the file-name patterns and column-name suffixes searched
#' for/produced across the package (erosivity rasters, phenology rasters,
#' C-factor output columns).
#'
#' @param year Numeric. Calendar year to generate patterns for.
#' @param resolution Character. Temporal resolution, one of \code{"day"},
#'   \code{"week"}, \code{"2-week"}, \code{"month"}, \code{"2-month"},
#'   \code{"3-month"}, \code{"4-month"}, \code{"6-month"}, or \code{"year"}.
#'   Matched via \code{match.arg()}.
#' @param sep Character. Separator between the year and the period label
#'   (default \code{"_"}).
#' @param verbose Logical. Currently unused (reserved for future progress
#'   messages, default \code{TRUE}).
#'
#' @return
#'   Character vector of date-pattern labels, e.g. \code{"2018_01", "2018_02", ...}
#'   for \code{resolution = "month"}, or the numeric \code{year} unchanged for
#'   \code{resolution = "year"}.
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
generate.date.patterns <- function(
    year,
    resolution = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    sep        = "_",
    verbose    = TRUE
) {

  # Valider les arguments
  if (!is.numeric(year)) {
    stop("Year must be numeric.")
  }

  resolution <- match.arg(resolution)

  # Créer une séquence de dates complètes pour l'année
  start.date <- as.Date(paste0(year, "-01-01"))
  end.date   <- as.Date(paste0(year, "-12-31"))
  all.dates  <- seq.Date(start.date, end.date, by = "day")


  num.seq <- switch(
    resolution,
    "DOY"      = seq(1, length(all.dates)),
    "week"     = seq(1, 52),
    "2-week"   = seq(1, 26),
    "month"    = seq(1, 12),
    "2-month"  = seq(1, 12, by = 2),
    "3-month"  = seq(1, 12, by = 3),
    "4-month"  = seq(1, 12, by = 4),
    "6-month"  = seq(1, 12, by = 6),
  )

  if (resolution == "DOY") {
    num.seq <- sprintf("%03d", num.seq)
  } else {
    num.seq <- sprintf("%02d", num.seq)
  }

  patterns <- switch(
    resolution,
    "DOY"     = paste(year, num.seq, sep = sep),
    "day"     =        format(all.dates, paste("%Y", "%m", "%d", sep = sep)),
    "week"    = unique(format(all.dates, paste("%Y", num.seq,    sep = sep))),
    "2-week"  = unique(format(all.dates, paste("%Y", num.seq,    sep = sep))),
    "month"   = unique(format(all.dates, paste("%Y", num.seq,    sep = sep))),
    "2-month" = unique(format(all.dates, paste("%Y", num.seq,    sep = sep))),
    "3-month" = unique(format(all.dates, paste("%Y", num.seq,    sep = sep))),
    "4-month" = unique(format(all.dates, paste("%Y", num.seq,    sep = sep))),
    "6-month" = unique(format(all.dates, paste("%Y", num.seq,    sep = sep))),
    "year"    = year
  )

  return(patterns)
}
