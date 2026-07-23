#' Build a Day-of-Year Phenological Stage Calendar
#'
#' Assigns a phenological stage label to each day of a target year, based on
#' a set of named stage transition dates. Supports dates without explicit
#' year information (e.g. \code{"\%d-\%b"}), automatically reconstructing
#' years and handling a single overwintering boundary (i.e. stages spanning
#' two calendar years).
#'
#' @param stage.dates A named vector of dates (character or \code{Date}),
#'   giving the transition date for each phenological stage. Names are used
#'   as stage identifiers (unless \code{stage.labels} is supplied).
#' @param year Numeric. Single reference year used to anchor the stage
#'   dates and, together with \code{period.focus}, to determine the target
#'   calendar year.
#' @param period.focus Character. Either \code{"preparation"} or \code{"harvest"}
#'   (default), indicating whether \code{year} refers to the year of the
#'   first or the last stage. Determines the year of the returned calendar
#'   when stages span an overwintering period.
#' @param stage.labels Optional character vector of the same length as
#'   \code{stage.dates}, giving custom stage labels. If \code{NULL}
#'   (default), the names of \code{stage.dates} are used.
#' @param stage.start Character. Identifier of the first stage, used to
#'   determine \code{focus.stage} when \code{stage.labels} is not supplied
#'   and \code{period.focus = "preparation"}.
#' @param stage.end Character. Identifier of the last stage, used to
#'   determine \code{focus.stage} when \code{stage.labels} is not supplied
#'   and \code{period.focus = "harvest"}.
#' @param date.format Character. Date format of \code{stage.dates}
#'   (default \code{"\%Y-\%m-\%d"}). Formats without year information (e.g.
#'   \code{"\%d-\%b"}) are supported: years are reconstructed assuming stages
#'   are supplied in chronological order, with at most one year boundary
#'   (overwintering) allowed.
#' @param return.year Logical. If \code{TRUE}, returns a list containing
#'   both the calendar and the resolved target year. Default \code{FALSE}.
#' @param verbose Logical. If \code{TRUE} (default), prints informative
#'   messages about year reconstruction and focus stage resolution.
#'
#' @return If \code{return.year = FALSE} (default), a character vector of
#'   length 365 or 366 (depending on the target year), giving the stage
#'   label for each day of the year (\code{NA} before the first stage). If
#'   \code{return.year = TRUE}, a list with elements \code{"calendar"} (the
#'   same vector) and \code{"year"} (the resolved target year).
#'
#' @details
#' At most one year boundary (i.e. a decrease in date when parsed without
#' year information) is allowed among \code{stage.dates}; more than one
#' triggers an error, as this would indicate an ambiguous or invalid
#' phenological sequence.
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
