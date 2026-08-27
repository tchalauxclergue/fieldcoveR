#' Compute the duration (in days) between consecutive phenological stages
#'
#' Converts a set of phenological stage dates to day-of-year, corrects for at
#' most one year-boundary crossing (overwintering), and derives the duration
#' between each stage and the next. Stages flagged as skipped
#' (\code{skip.stages}) are excluded from the duration calculation and
#' re-inserted afterwards with a duration of \code{0}.
#'
#' @param stages.date Character vector of stage dates, in the same order as
#'   \code{all.stages}, formatted according to \code{date.format}. Entries
#'   equal to \code{skip.stages} are treated as not recorded.
#' @param all.stages Character vector giving the full, ordered set of
#'   phenological stage names matching \code{stages.date}.
#' @param year Single numeric. Year used to resolve stage dates to
#'   day-of-year.
#' @param final.stage.duration Integer. Conventional duration (in days)
#'   assigned to the last stage in \code{all.stages} (default \code{1L}).
#' @param date.format Character. Date format of \code{stages.date}, as used
#'   by \code{\link[base]{strptime}}.
#' @param skip.stages Character. Placeholder value in \code{stages.date}
#'   indicating a stage was not recorded (default \code{"n.r."}).
#' @param return.all Logical. If \code{TRUE}, also returns the raw and
#'   year-corrected day-of-year values (default \code{FALSE}).
#'
#' @return
#'   If \code{return.all = FALSE} (default): a named numeric vector of stage
#'   durations (in days), one per entry in \code{all.stages} (\code{0} for
#'   skipped stages).
#'
#'   If \code{return.all = TRUE}: a list with \code{DOY} (raw day-of-year),
#'   \code{corrected.DOYs} (year-boundary-corrected day-of-year) and
#'   \code{duration} (as above).
#'
#' @seealso \code{\link{calendar.to.DOY}}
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

  raw.doys <- fieldcoveR::calendar.to.DOY(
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
        values = stats::setNames(0L, all.stages[pos]),
        after  = pos - 1L
      )
      raw.doys <- append(
        x      = raw.doys,
        values = stats::setNames(NA_integer_, all.stages[pos]),
        after  = pos - 1L
      )
      corr.doys <- append(
        x      = corr.doys,
        values = stats::setNames(NA_integer_, all.stages[pos]),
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


