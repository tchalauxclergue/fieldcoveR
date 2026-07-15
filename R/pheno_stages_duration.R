#' Compute Durations Between Phenological Stages
#'
#' Calculates the number of days between consecutive phenological stages
#' from calendar dates, handling stages that are skipped (not recorded)
#' and stages that span a year boundary (e.g. overwintering crops sown
#' the previous calendar year).
#'
#' @param stages.date Character vector of stage dates, in the same order
#'   as \code{all.stages}. Entries matching \code{skip.stages} are treated
#'   as missing/not recorded.
#' @param all.stages Character vector giving the full, ordered set of
#'   phenological stage names corresponding to \code{stages.date}.
#' @param year Integer. Reference year used to convert dates to
#'   day-of-year (DOY). See \code{\link{calendar.to.DOY}}.
#' @param final.stage.duration Integer. Conventional duration (in days)
#'   assigned to the last stage in \code{all.stages} (e.g. harvest = 1 day
#'   by definition). Default \code{1L}.
#' @param date.format Character. Date format string (as used by
#'   \code{\link[base]{strptime}}) matching \code{stages.date}, e.g. \code{"\%d-\%b"}.
#' @param skip.stages Character vector of placeholder values in
#'   \code{stages.date} indicating a stage was not recorded (e.g. \code{"n.r."}).
#'   Default \code{"n.r."}.
#' @param return.all Logical. If \code{FALSE} (default), returns only the
#'   named vector of stage durations. If \code{TRUE}, also returns the raw
#'   and year-corrected DOYs, useful for diagnostics.
#'
#' @details
#' Stages are first converted to day-of-year using \code{\link{calendar.to.DOY}}.
#' If exactly one negative jump is detected between consecutive stage DOYs,
#' this is interpreted as a year boundary (stages before the jump belong to
#' \code{year - 1}) and their DOYs are shifted to negative values so that
#' durations remain correctly ordered. More than one such jump is treated as
#' an inconsistency in the input dates and raises an error.
#'
#' Stage durations are computed as the difference between consecutive
#' (corrected) DOYs. The final stage in \code{all.stages} is not derived
#' from a date difference and is instead assigned \code{final.stage.duration}.
#'
#' Stages flagged as skipped (via \code{skip.stages}) are excluded from the
#' DOY/duration calculations, then re-inserted into the result with a
#' duration of \code{0} at their original position, so the returned vector(s)
#' always align with \code{all.stages}.
#'
#' @return
#' If \code{return.all = FALSE}: a named integer vector of stage durations
#' (days), in the order of \code{all.stages}, with skipped stages set to \code{0}.
#'
#' If \code{return.all = TRUE}: a list with three named elements, each
#' aligned to \code{all.stages}:
#' \describe{
#'   \item{\code{DOY}}{Raw day-of-year for each stage (\code{NA} for skipped stages).}
#'   \item{\code{corrected.DOYs}}{DOY adjusted for year boundary, if any (\code{NA} for skipped stages).}
#'   \item{\code{duration}}{Stage durations in days (\code{0} for skipped stages).}
#' }
#'
#' @examples
#' \dontrun{
#' pheno.stages.duration(
#'   stages.date = c("15-Oct", "n.r.", "10-Mar", "25-Mar", "05-Apr", "20-Apr"),
#'   all.stages  = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
#'   year        = 2024,
#'   date.format = "%d-%b"
#' )
#' }
#'
#' @seealso \code{\link{calendar.to.DOY}}, \code{\link{duration.to.DOY}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
pheno.stages.duration <- function(
    stages.date,
    all.stages,
    year,
    final.stage.duration = 1L,
    date.format,
    skip.stages          = "n.r.",
    return.all           = FALSE
) {

  # ----------- Step 1: Detect and remove skipped stages -----------

  is.skipped <- stages.date %in% skip.stages
  skipped.positions <- which(is.skipped)
  active.stages     <- all.stages[!is.skipped]
  active.dates      <- stages.date[!is.skipped]

  # ----------- Step 2: Compute raw DOYs for active stages only -----------

  raw.doys <- CoveR::calendar.to.DOY(
    date   = active.dates,
    year   = year,
    format = date.format
  )
  names(raw.doys) <- active.stages

  # ----------- Step 3: Detect year boundary -----------
  # A single negative diff indicates that preceding stages belong to year - 1.

  days.prev.year <- if (
    as.integer(format(as.Date(paste0(year - 1L, "-12-31")), "%j")) == 366L
  ) 366L else 365L

  boundary <- which(diff(raw.doys) < 0)

  if (length(boundary) > 1) {
    stop(
      "More than one year boundary detected in stage DOYs. \nPlease check the dates in `ref.pheno.data`."
    )
  }

  # ----------- Step 4: Adjust DOYs for previous-year stages -----------

  corr.doys <- raw.doys

  if (length(boundary) == 1) {
    prev.idx <- seq_len(boundary)
    corr.doys[prev.idx] <- -(days.prev.year - raw.doys[prev.idx])
  }

  # ----------- Step 5: Compute durations between consecutive active stages -----------

  n.active <- length(active.stages)
  stages.duration <- diff(corr.doys)
  names(stages.duration) <- active.stages[seq_len(n.active - 1L)]

  # Add final stage duration (e.g. H = 1 day by definition)
  stages.duration[active.stages[n.active]] <- final.stage.duration


  # ----------- Step 6: Re-insert skipped stages with duration 0 -----------
  if (length(skipped.positions) > 0L) {

    for (pos in skipped.positions) {
      stages.duration <- append(
        x      = stages.duration,
        values = setNames(0L, all.stages[pos]),
        after  = pos - 1L
      )
      raw.doys <- append(
        x      = raw.doys,
        values = setNames(NA_integer_, all.stages[pos]),
        after  = pos - 1L
      )
      corr.doys <- append(
        x      = corr.doys,
        values = setNames(NA_integer_, all.stages[pos]),
        after  = pos - 1L
      )
    }
    # After re-insertion, enforce canonical stage order as names
    names(stages.duration) <- all.stages
    names(raw.doys)        <- all.stages
    names(corr.doys)       <- all.stages
  }


  # ----------- Return -----------

  to.return <- if (return.all) {
    list(
      "DOY"            = raw.doys,
      "corrected.DOYs" = corr.doys,
      "duration"       = stages.duration
    )
  } else {
    stages.duration
  }

  return(to.return)
}


