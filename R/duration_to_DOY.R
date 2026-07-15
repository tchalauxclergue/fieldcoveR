#' Convert Stage Durations into Calendar Dates
#'
#' Reconstructs the calendar date of each phenological stage from a set of
#' stage durations (in days), anchored on the known date of the start stage
#' (\code{stage.start}). Handles overwintering crops (where preparation/sowing
#' occurs in the calendar year preceding \code{year}) either from an explicit
#' flag or by inference from the provided dates.
#'
#' @param stages.duration Named numeric vector of stage durations (days),
#'   with names matching every entry in \code{all.stages}. Typically the
#'   output of \code{\link{pheno.stages.duration}}.
#' @param new.stage.start.date Character. Date of the start stage (\code{stage.start}),
#'   formatted according to \code{date.format} (e.g. \code{"15-Oct"}).
#' @param stage.start Character. Name of the start/anchor stage. Must be the
#'   first stage in \code{crop.stages}. Default \code{"SB"}.
#' @param new.stage.end.date Character or \code{NULL}. Optional date of the final stage
#'   (\code{stage.end}), used to infer \code{overwintering} when it is not
#'   supplied explicitly. Default \code{NULL}.
#' @param stage.end Character. Name of the final stage. Default \code{"H"}.
#' @param year Integer. Reference (harvest/final) calendar year to which
#'   stage dates are anchored.
#' @param all.stages Character vector giving the full, ordered set of
#'   phenological stage names (preparation + crop stages).
#' @param crop.stages Character vector giving the ordered crop-cycle stages
#'   (excluding preparation stages), starting with \code{stage.start}.
#' @param prep.stages Character vector of preparation stage(s) occurring
#'   before \code{stage.start} (e.g. \code{"F"} for field preparation/fallow).
#' @param date.format Character. Date format string (as used by
#'   \code{\link[base]{strptime}}/\code{\link[base]{format}}), e.g. \code{"\%d-\%b"}.
#' @param overwintering Logical or \code{NULL}. If \code{TRUE}/\code{FALSE},
#'   forces whether \code{new.stage.start.date} belongs to \code{year - 1}. If \code{NULL}
#'   (default), it is inferred automatically (see Details).
#'
#' @details
#' \strong{Overwintering inference (when \code{overwintering = NULL}):}
#' \itemize{
#'   \item If \code{new.stage.end.date} is provided, overwintering is inferred by
#'     comparing the (provisional) start date, back-shifted by the total
#'     preparation-stage duration, to \code{new.stage.end.date} in the same nominal
#'     year: if the start would fall \emph{after} the final-stage date, the
#'     crop must have started the previous year.
#'   \item If \code{new.stage.end.date} is \code{NULL}, overwintering is inferred by
#'     projecting forward from \code{new.stage.start.date} using the total stage duration
#'     and checking whether the resulting date falls outside \code{year}.
#' }
#'
#' \strong{Date reconstruction:}
#' \itemize{
#'   \item \code{stage.start} is anchored at \code{new.stage.start.date} (in \code{year - 1}
#'     if overwintering, otherwise \code{year}).
#'   \item Subsequent crop stages are obtained by cumulative addition of
#'     \code{stages.duration} from \code{stage.start} onward. If the final
#'     stage's duration equals \code{1} day (the conventional single-day
#'     harvest duration), it is excluded from the cumulative sum and instead
#'     placed exactly \code{1} day after the preceding stage.
#'   \item Preparation stage(s) are obtained by \emph{subtracting} their
#'     duration from \code{new.stage.start.date}, since preparation duration is defined
#'     as the number of days \emph{before} \code{stage.start}.
#' }
#'
#' \code{stage.start} must currently be the first entry of \code{crop.stages};
#' this is enforced by an explicit check, since the cumulative-sum logic
#' assumes this anchor position.
#'
#' @return A list with three elements, each covering all stages in
#'   \code{all.stages} order:
#' \describe{
#'   \item{\code{calendar.date}}{\code{POSIXlt} vector of full reconstructed
#'     stage dates (with year).}
#'   \item{\code{calendar.format}}{Character vector of stage dates formatted
#'     according to \code{date.format} (no year, unless included in
#'     \code{date.format}).}
#'   \item{\code{DOY}}{Named integer vector of day-of-year for each stage.}
#' }
#'
#' @examples
#' \dontrun{
#' duration.to.DOY(
#'   stages.duration = c(F = 20, SB = 25, P10PrC = 15, P50PrC = 10, P75PrC = 15, H = 1),
#'   new.stage.start.date  = "15-Oct",
#'   new.stage.end.date  = "20-Apr",
#'   year     = 2024
#' )
#' }
#'
#' @seealso \code{\link{pheno.stages.duration}}, \code{\link{calendar.to.DOY}}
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
    all.stages         = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages        = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    prep.stages        = c("F"),
    date.format        = "%d-%b",
    overwintering      = NULL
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

  # If overwintering is not specified, we infer it from the fact that
  # start.date + total duration must land on `year`.
  if (is.null(overwintering)) {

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

      overwintering <- start.date > fs.date

    } else {
      # All stages duration
      duration <- sum(stages.duration)

      # Calculate the new ending date from SS date
      last.date.candidate <- start.date + as.difftime(duration, units = "days")

      overwintering <- format(last.date.candidate, "%Y") != as.character(year)
    }
  }


  # ---------- Step 2: Fix the reference year for new.stage.start.date ----------

  start.year <- if (overwintering) { year - 1L } else { year }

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
