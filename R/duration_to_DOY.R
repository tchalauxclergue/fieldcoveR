#' Reconstruct phenological stage dates from stage durations
#'
#' Given the duration (in days) of each phenological stage and an observed
#' anchor date for \code{stage.start} (and optionally \code{stage.end}),
#' reconstructs the calendar date of every stage in \code{all.stages}: crop
#' stages are placed by adding cumulative durations forward from
#' \code{stage.start}, and preparation stages are placed by subtracting
#' durations backward from \code{stage.start}.
#'
#' @param stages.duration Named numeric vector giving the duration (in days)
#'   of each stage in \code{all.stages}.
#' @param new.stage.start.date Character. Observed date of \code{stage.start},
#'   formatted according to \code{date.format}.
#' @param stage.start Character. Name of the anchor stage that
#'   \code{new.stage.start.date} refers to. Must be the first stage in
#'   \code{crop.stages} (default \code{"SB"}).
#' @param new.stage.end.date Character or \code{NULL}. Observed date of
#'   \code{stage.end}, used only to help infer \code{is.overwintering} when it is
#'   not supplied directly.
#' @param stage.end Character. Name of the final stage (default \code{"H"}).
#' @param year Single numeric/integer. Calendar year \code{new.stage.start.date}
#'   is anchored to (before any is.overwintering correction).
#' @param all.stages Character vector giving the full, ordered set of
#'   phenological stage names (preparation + crop stages).
#' @param crop.stages Character vector giving the ordered crop-cycle stages,
#'   starting with \code{stage.start} and ending with \code{stage.end}.
#' @param prep.stages Character vector of preparation stage(s) occurring
#'   before \code{stage.start} (e.g. \code{"F"}).
#' @param date.format Character. Date format string, as used by
#'   \code{\link[base]{strptime}}, e.g. \code{"\%d-\%b"}.
#' @param is.overwintering Logical or \code{NULL}. Whether \code{stage.start}
#'   falls in the calendar year before \code{year}. If \code{NULL} (default),
#'   inferred from \code{new.stage.end.date} (or, if that is also \code{NULL},
#'   from the total stage duration).
#'
#' @return A list with:
#'   \itemize{
#'     \item \code{calendar.date}: named \code{POSIXlt} dates for each stage
#'       in \code{all.stages}.
#'     \item \code{calendar.format}: the same dates, formatted with
#'       \code{date.format}.
#'     \item \code{DOY}: named integer day-of-year for each stage.
#'   }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
duration.to.DOY <- function(
    stages.duration,
    new.stage.start.date,
    stage.start        = "SB",
    new.stage.end.date = NULL,
    stage.end          = "H",
    year,
    all.stages         = c("F", "SB", "P10pct", "P50pct", "P75pct", "H"),
    crop.stages        = c("SB", "P10pct", "P50pct", "P75pct", "H"),
    prep.stages        = c("F"),
    date.format        = "%d-%b",
    is.overwintering   = NULL
) {

  # ---------- Argument validation ----------

  if (missing(new.stage.start.date)) {
    stop("`new.stage.start.date` is required to determine the first cultivation practice date.")
  }
  if (!is.character(new.stage.start.date)) {
    stop("`new.stage.start.date` must be a character vector.")
  }

  if (missing(year)) {
    stop("`year` is required to anchor stage dates to a calendar year.")
  }

  if (!is.null(new.stage.end.date) && !is.character(new.stage.end.date)) {
    stop("`new.stage.end.date` must be a character vector when provided.")
  }

  if (!all(all.stages %in% names(stages.duration))) {
    stop("`stages.duration` must have names matching every entry in `all.stages`.")
  }

  # `stage.start` must currently be the first stage chronologically; the
  # cumulative-sum logic in Step 3 assumes this anchor position.
  if (match(stage.start, crop.stages) != 1) {
    stop(
      "`stage.start` must currently be the first stage in `all.stages` "
    )
  }

  format.with.year <- sprintf("%s %%Y", date.format)


  # ---------- Step 1: Determine the starting year of new.stage.start.date ----------

  # If is.overwintering is not specified, we infer it from the fact that
  # start.date + total duration must land on `year`.
  if (is.null(is.overwintering)) {

    ss.date <- strptime(
      sprintf("%s %d", new.stage.start.date, year),
      format = format.with.year
    )

    if (!is.null(prep.stages)) {
      start.date <- ss.date - as.difftime(sum(stages.duration[prep.stages]), units = "days")
    } else {
      start.date <- ss.date
    }

    if (!is.null(new.stage.end.date)) {

      fs.date <- strptime(
        sprintf("%s %d", new.stage.end.date, year),
        format = format.with.year
      )

      is.overwintering <- start.date > fs.date

    } else {
      # All stages duration
      duration <- sum(stages.duration)

      # Calculate the new ending date from SS date
      last.date.candidate <- start.date + as.difftime(duration, units = "days")

      is.overwintering <- format(last.date.candidate, "%Y") != as.character(year)
    }
  }


  # ---------- Step 2: Fix the reference year for new.stage.start.date ----------

  start.year <- if (is.overwintering) { year - 1L } else { year }

  ss.date <- strptime(
    sprintf("%s %d", new.stage.start.date, start.year),
    format = format.with.year
  )


  # ---------- Step 3: Reconstruct dates for each stage ----------

  # ---- Starting stage.start anchor ----
  starting.stage <- ss.date
  names(starting.stage) <- stage.start


  # ---- Crop stages: cumulative addition from ss.date (SB is day 0 reference) ----
  # Remove the final stage duration
  remaining.stages <- if (stages.duration[stage.end] == 1) {
    crop.stages[!crop.stages %in% stage.end]
  } else {
    crop.stages
  }

  # Crop stages without the final stage
  crop.durations <- stages.duration[remaining.stages]

  # Cumulative duration of each stage
  cum.durations.crop <- cumsum(crop.durations)

  # Date resulting from the addition of cumulative duration compared to the first stage
  stages.dates.crop <- ss.date + as.difftime(cum.durations.crop, units = "days")

  # All stages after the first stage including the last stage
  names(stages.dates.crop) <- crop.stages[!crop.stages %in% stage.start]


  # ---- Preparation stage(s): subtraction from ss.date ----
  # F duration represents the number of days BEFORE SB (i.e., F ends where SB begins)
  prep.durations <- stages.duration[prep.stages]

  stage.dates.prep <- ss.date - as.difftime(prep.durations, units = "days")

  names(stage.dates.prep) <- prep.stages


  # ---- Combine in the correct stage order ----
  # The use of `all.stages` ensures that stage order is respected
  stage.dates.full.cal <- c(stage.dates.prep, starting.stage, stages.dates.crop)[all.stages]


  # ---- Formatting dates -----

  # With year
  stage.dates.full.cal <- strptime(stage.dates.full.cal, format = "%Y-%m-%d")

  # Calendar dates according to the `date.format`
  stage.dates.cal <- format(stage.dates.full.cal, date.format)

  # Convert to DOY
  stage.dates.doy <- as.integer(stage.dates.full.cal$yday) + 1L
  names(stage.dates.doy) <- all.stages


  # ---------- Return ----------

  return(
    list(
      "calendar.date"   = stage.dates.full.cal,
      "calendar.format" = stage.dates.cal,
      "DOY"             = stage.dates.doy
    )
  )
}
