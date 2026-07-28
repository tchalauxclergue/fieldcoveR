#' Build a Daily Calendar of Phenological Stage Labels for a Year
#'
#' Given a set of phenological stage dates, builds a day-by-day calendar
#' spanning the target calendar year, where each day is labelled with the
#' stage active on that day (the last stage whose date is on or before it).
#' Handles crops that overwinter (stage dates spanning a year boundary) by
#' anchoring the target year to whichever end of the cycle \code{period.focus}
#' points to.
#'
#' @param stage.dates Named vector of stage dates. Names are stage
#'   identifiers; values are date strings (see \code{date.format}).
#' @param year Single numeric. Reference year used to resolve stage dates
#'   when \code{date.format} does not itself encode a year.
#' @param period.focus Character. Either \code{"harvest"} (default; the
#'   calendar year is anchored to the last stage) or \code{"preparation"}
#'   (anchored to the first stage).
#' @param stage.labels Character vector of stage labels matching
#'   \code{stage.dates} in order. Defaults to \code{names(stage.dates)}.
#' @param stage.start Character. Name of the first stage, used as a fallback
#'   focus stage when \code{stage.labels} is \code{NULL} and
#'   \code{period.focus = "preparation"} (default \code{"SB"}).
#' @param stage.end Character. Name of the last stage, used as a fallback
#'   focus stage when \code{stage.labels} is \code{NULL} and
#'   \code{period.focus = "harvest"} (default \code{"H"}).
#' @param date.format Character. Format of \code{stage.dates}. If it contains
#'   \code{\%Y}/\code{\%y}, dates are parsed as-is; otherwise \code{year} is
#'   appended and at most one year-boundary crossing is detected and corrected
#'   (default \code{"\%Y-\%m-\%d"}).
#' @param return.year Logical. If \code{TRUE}, also returns the resolved
#'   target year (default \code{FALSE}).
#' @param verbose Logical. If \code{TRUE} (default), prints informative
#'   messages about date parsing and year resolution.
#'
#' @return
#'   If \code{return.year = FALSE} (default): a character vector of length
#'   365/366, the stage label for each day of the target year (\code{NA}
#'   before the first stage date).
#'
#'   If \code{return.year = TRUE}: a list with \code{calendar} (as above) and
#'   \code{year} (the resolved target year).
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
stage.calendar.DOY <- function(
    stage.dates,
    year,
    period.focus  = c("harvest", "preparation"),
    stage.labels  = NULL,
    stage.start   = "SB",
    stage.end     = "H",
    date.format   = "%Y-%m-%d", # date.format = "%d-%b"
    return.year   = FALSE,
    verbose       = TRUE
){

  # ----- Input validation -----

  if (missing(period.focus)) {
    period.focus <- "harvest"
  }
  period.focus <- match.arg(period.focus)


  if (missing(stage.dates) || length(stage.dates) == 0) {
    stop("'stage.dates' must be a non-empty named vector of dates.")
  }
  if (is.null(names(stage.dates)) || any(names(stage.dates) == "")) {
    stop("'stage.dates' must be named (stage identifiers).")
  }
  if (missing(year) || !is.numeric(year) || length(year) != 1) {
    stop("'year' must be a single numeric value.")
  }

  # ----- Detect whether 'date.format' includes year information

  has.year <- grepl(pattern = "%Y|%y", x = date.format)


  if (!has.year) {

    if (verbose) {
      message(
        "Message: 'date.format' ('", date.format, "') does not contain year information.",
        " Reconstructing years assuming stages are supplied in chronological order, with ",
        "the LAST stage anchored to 'year' (overwintering-aware)."
        )
    }

    # Date format with year
    format.with.year <- sprintf("%s %%Y", date.format)

    # Convert SS and FS string to POSIX
    stage.dates.corr <- as.Date(
      sprintf("%s %d", stage.dates, year),
      format = format.with.year
    )

    boundary <- which(diff(stage.dates.corr) < 0)

    if (length(boundary) > 1) {
      stop( "More than one year boundary detected in stage DOYs. \nPlease check the dates in 'ref.pheno.data'." )
    }

    if (length(boundary) == 1) {

      assigned.year <- year - 1

      prev.idx <- seq_len(boundary)

      stage.dates.corr[prev.idx] <- as.Date(
        paste0(assigned.year, "-", format(stage.dates.corr[prev.idx], "%m-%d")),
        format = "%Y-%m-%d"
      )

      date.format <- "%Y-%m-%d"

    }

    names(stage.dates.corr) <- names(stage.dates)

    stage.dates <- stage.dates.corr

  } else {

    # ----- Parse dates directly (year already present) -----
    stage.dates <- as.Date(stage.dates, format = date.format)

    if (any(is.na(stage.dates))) {
     if (verbose) { message(
        "Some 'stage.dates' could not be parsed as dates. Check the input 'date.format' (currently: ",
        date.format, ").\n", paste(names(stage.dates), collapse = "   "), "\n", paste(stage.dates, collapse = "   "), "\n\n NA stage(s) are going to be removed."
      ) }

      idx.na <- which(is.na(unname(stage.dates)))

      stage.dates <- stage.dates[-idx.na]

      stage.labels <- names(stage.dates)
    }
  }

  # ----- Derive stage labels -----

  if (is.null(stage.labels)) {
    if (verbose) { message("Using 'stages.dates' names as filling information, else set 'stage.labels'.") }
    stage.labels <- names(stage.dates)

  } else if (length(stage.labels) != length(stage.dates)) {
    stop("'stage.labels' must have the same length as 'stage.dates'.")
  }


  # ----- Force ordering of stages chronologically -----

  if (length(stage.dates) > 1) {
    ord <- order(stage.dates)
    stage.dates <- stage.dates[ord]
    stage.labels <- stage.labels[ord]
  }

  # ----- Switch focus between start or end year -----
  # if the focus is on the end -> the year is the one of 'stage.end'
  # or to 'start' -> the year of the 'stage.start'

  if (period.focus == "preparation") {
    if (!is.null(stage.labels)) {
      focus.stage <- stage.labels[1]
    } else {
      focus.stage <- stage.start
    }

  } else if (period.focus == "harvest") {
    if (!is.null(stage.labels)) {
      focus.stage <- stage.labels[length(stage.labels)]
    } else {
      focus.stage <- stage.end
    }
  }

  if (verbose) { message("'period.focus = ", period.focus, "' set to stage '", focus.stage, "'") }

  # Extract the year
  focus.year <- as.Date(x = stage.dates[focus.stage], format = "%Y-%m-%d")
  focus.year <- format(focus.year, "%Y")
  focus.year <- as.integer(x = focus.year)


  if (focus.year == year && period.focus == "preparation") {
    if (verbose) { message("Since all stage happen during a single year. No difference should be observed by changing 'focus.period'.") }
  }

  # ----- Build target year day sequence -----

  year.start <- as.Date(sprintf("%d-01-01", focus.year))
  year.end   <- as.Date(sprintf("%d-12-31", focus.year))
  all.days   <- seq(from = year.start, to = year.end, by = "day")


  # ----- Assign stage label to each day -----

  # For each day, find the last stage transition date <= day considering stages that started the year before
  stage.idx <- findInterval(
    x = all.days,
    vec = stage.dates
  )

  # If some days are before then leave empty space
  stage.idx[stage.idx == 0] <- NA

  # Filled the calendar with labels
  filled.labels <- stage.labels[stage.idx]


  # ----- RESULT -----
  if (return.year) {
    result <- list(
      "calendar" = filled.labels,
      "year"     = focus.year
    )
  } else {
    result <- filled.labels
  }

  return(result)
}
