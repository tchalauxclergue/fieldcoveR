#' Compute the C-factor from Phenological Stages, SLR and dt.erosivity Data
#'
#' Computes the annual and resolution-wise soil loss ratio (SLR)-weighted
#' C-factor (RUSLE-type cover-management factor) for a given crop and year,
#' by combining phenological stage dates, reference SLR values per stage,
#' and rainfall dt.erosivity data. Phenological dates can either be used as-is
#' from the reference data or adapted to new start/end dates via
#' \code{\link{adapt.pheno.dates}}.
#'
#' @param ref.pheno.data A data frame containing reference phenological
#'   stage dates for one or more crops/conditions.
#' @param pheno.columns,pheno.values Column names and corresponding values
#'   used by \code{\link[CoveR]{crop.finder}} to select the relevant row(s)
#'   in \code{ref.pheno.data}.
#' @param new.stage.start.date,new.stage.end.date Optional new dates for
#'   \code{stage.start} and \code{stage.end}. If both are supplied, the
#'   phenological calendar is rescaled via
#'   \code{\link[CoveR]{adapt.pheno.dates}}; if either is \code{NULL}
#'   (default), the reference dates are used unmodified.
#' @param stage.start,stage.end Character. Identifiers of the first and
#'   last phenological stages (default \code{"SB"} and \code{"H"}), used
#'   both for adapting dates and as focus stages in the stage calendar.
#' @param year Numeric. Reference year used to anchor phenological dates
#'   and to resolve the target calendar year (see
#'   \code{\link[CoveR]{stage.calendar.DOY}}).
#' @param period.focus Character. Either \code{"start"} or \code{"end"},
#'   indicating whether \code{year} refers to the first or the last stage.
#'   Passed to \code{\link[CoveR]{stage.calendar.DOY}}.
#' @param pheno.date.format Character. Date format of the phenological
#'   information).
#' @param ref.SLR.data A data frame containing reference SLR (%) values
#'   per phenological stage.
#' @param SLR.columns,SLR.values Column names and corresponding values
#'   used by \code{\link[CoveR]{crop.finder}} to select the relevant row(s)
#'   in \code{ref.SLR.data}.
#' @param dt.erosivity A numeric vector of daily rainfall erosivity values for
#'   \code{focus.year}. The number of value should fit with \code{resolution}.
#' @param resolution Character. Temporal resolution used to aggregate SLR,
#'   dt.erosivity and C-factor (one of \code{"day"}, \code{"week"},
#'   \code{"2-week"}, \code{"month"}, \code{"2-month"}, \code{"3-month"},
#'   \code{"4-month"}, \code{"6-month"}, \code{"year"}).
#' @param aggregate.FUN Function used to aggregate SLR values within each
#'   resolution period (default \code{mean}).
#' @param na.rp Logical. Whether to handle/replace missing values during
#'   aggregation (passed to the underlying aggregation functions). Default
#'   \code{TRUE}.
#' @param round.digits Integer. Number of decimal digits used when
#'   rounding intermediate aggregated SLR values. Default \code{2}.
#' @param all.stages Character vector of all phenological stage
#'   identifiers, in chronological order (default \code{c("F", "SB",
#'   "P10PrC", "P50PrC", "P75PrC", "H")}).
#' @param crop.stages Character vector of stage identifiers belonging to
#'   the cropping period (used by \code{adapt.pheno.dates} when new dates
#'   are supplied).
#' @param prep.stages Character vector of stage identifiers belonging to
#'   the soil preparation period (used by \code{adapt.pheno.dates} when new
#'   dates are supplied).
#' @param pheno.skip.format Character. Placeholder value indicating a
#'   skipped/unobserved stage in phenological data (default \code{"n.r."}).
#' @param stage.end.duration Integer. Duration (in days) assigned to the
#'   final stage when adapting phenological dates. Default \code{1L}.
#' @param digits.rel Integer. Number of decimal digits used for relative
#'   erosivity (REI) aggregation and for relative stage duration
#'   adjustments. Default \code{4}.
#' @param round.Cfac Integer. Number of decimal digits used to round the
#'   resolution-wise and annual C-factor. Default \code{2}.
#' @param verbose Logical. If \code{TRUE} (default), prints informative
#'   messages at each processing step.
#' @param extensive.results Logical. If \code{TRUE}, returns all
#'   intermediate results (phenological dates, calendars, SLR/REI/C-factor
#'   series). If \code{FALSE} (default), only the resolution-wise and
#'   annual C-factor are returned.
#'
#' @return A list. If \code{extensive.results = FALSE} (default):
#' \describe{
#'   \item{Cfactor.resolution}{Named numeric vector of C-factor values per
#'     resolution period.}
#'   \item{Cfactor.annual}{Single numeric value, the annual C-factor
#'     (sum of \code{Cfactor.resolution}).}
#' }
#' If \code{extensive.results = TRUE}, additionally includes
#' \code{pheno.stage.dates}, \code{stage.calendar}, \code{SLR.calendar},
#' \code{SLR.resolution} and \code{REI.resolution}.
#'
#' @details
#' The C-factor is computed period-by-period as
#' \code{(SLR / 100) * REI}, where \code{SLR} is aggregated (e.g. averaged)
#' per resolution period and \code{REI} is the relative (normalized)
#' dt.erosivity summed per period. The annual C-factor is the sum of all
#' period-wise C-factor values.
#'
#' At most one year boundary (overwintering) is supported in the
#' phenological stage dates; more than one triggers an error.
#'
#' @seealso \code{\link[CoveR]{adapt.pheno.dates}},
#'   \code{\link[CoveR]{stage.calendar.DOY}},
#'   \code{\link[CoveR]{fill.in.calendar}},
#'   \code{\link[CoveR]{aggregate.by.resolution}},
#'   \code{\link[CoveR]{relative.by.resolution}},
#'   \code{\link[CoveR]{multiply.by.resolution}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.Cfactor <- function(
    ref.pheno.data,
    pheno.columns,
    pheno.values,
    new.stage.start.date = NULL,
    new.stage.end.date   = NULL,
    stage.start          = "SB",
    stage.end            = "H",
    year,
    period.focus         = c("start", "end"),
    pheno.date.format    = "%d-%b",
    ref.SLR.data,
    SLR.columns,
    SLR.values,
    dt.erosivity,
    resolution           = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    aggregate.FUN        = mean,
    na.rp                = TRUE,
    round.digits         = 2,
    all.stages           = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages          = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    prep.stages          = c("F"),
    pheno.skip.format    = "n.r.",
    stage.end.duration   = 1L,
    digits.rel           = 4,
    round.Cfac           = 2,
    verbose              = TRUE,
    extensive.results    = FALSE
) {

  # ----- Input validation -----

  resolution <- match.arg(resolution)
  period.focus <- match.arg(period.focus)

  date.format <- pheno.date.format

  if (missing(ref.pheno.data) || missing(pheno.columns) || missing(pheno.values)) {
    stop("`ref.pheno.data`, `pheno.columns` and `pheno.values` must all be supplied.")
  }
  if (missing(ref.SLR.data) || missing(SLR.columns) || missing(SLR.values)) {
    stop("`ref.SLR.data`, `SLR.columns` and `SLR.values` must all be supplied.")
  }
  if (missing(dt.erosivity)) {
    stop("`dt.erosivity` must be supplied.")
  }
  if (missing(year)) {
    stop("`year` must be supplied.")
  }

  no.new.dates <- is.null(new.stage.start.date) || is.null(new.stage.end.date)


  # ----- Step 1: Phenological stage dates (adapt or reference) -----

  if (no.new.dates) {

    if (verbose) message("No new stage dates supplied: using reference phenological dates as-is.")

    pheno.data.crop <- CoveR::crop.finder(
      data    = ref.pheno.data,
      columns = pheno.columns,
      values  = pheno.values
    )

    pheno.stage.dates <- pheno.data.crop[all.stages] |> unlist()

    # Date format with year
    format.with.year <- sprintf("%s %%Y", date.format)

    # Convert SS and FS string to POSIX
    stage.dates.corr <- as.Date(
      sprintf("%s %d", pheno.stage.dates, year),
      format = format.with.year
    )

    boundary <- which(diff(stage.dates.corr) < 0)

    if (length(boundary) > 1) {
      stop( "More than one year boundary detected in stage DOYs. \nPlease check the dates in `ref.pheno.data`." )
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

    names(stage.dates.corr) <- names(pheno.stage.dates)
    pheno.stage.dates <- stage.dates.corr

  } else {

    if (verbose) message("New stage dates supplied: adapting phenological dates.")

    pheno.data.crop <- CoveR::adapt.pheno.dates(
      ref.pheno.data       = ref.pheno.data,
      pheno.columns        = pheno.columns,
      pheno.values         = pheno.values,
      new.stage.start.date = new.stage.start.date,
      new.stage.end.date   = new.stage.end.date,
      stage.start          = stage.start,
      stage.end            = stage.end,
      year                 = year,
      date.format          = pheno.date.format,
      all.stages           = all.stages,
      crop.stages          = crop.stages,
      prep.stages          = prep.stages,
      skip.format          = pheno.skip.format,
      final.stage.duration = stage.end.duration,
      digits.rel.dur       = digits.rel
    )

    # Adapt all stage labels

    # Select only the new phenological dates
    adapted.stages <- paste0("Date.obs_", all.stages)
    pheno.stage.dates <- pheno.data.crop[adapted.stages]
    names(pheno.stage.dates) <- all.stages

    # Adapt some future labels:
    # stage.start <- paste0("Date.obs_", stage.start)
    # stage.end <- paste0("Date.obs_", stage.end)
  }

  # ----- Step 2: Build stage calendar (DOY) -----


  stage.calendar <- CoveR::stage.calendar.DOY(
    stage.dates  = pheno.stage.dates,
    year         = year,
    period.focus = period.focus,
    stage.labels = all.stages,
    stage.start  = stage.start,
    stage.end    = stage.end,
    date.format  = "%Y-%m-%d",
    return.year  = TRUE,
    verbose      = verbose
  )

  stage.calendar.SLR <- stage.calendar$calendar
  focus.year <- stage.calendar$year


  # ----- Step 3: Fill calendar with SLR values -----

  # Extract SLR information from reference
  crop.SLR.ref <- CoveR::crop.finder(
    data    = ref.SLR.data,
    columns = SLR.columns,
    values  = SLR.values
  )
  crop.SLR <- crop.SLR.ref[all.stages] |> unlist()

  SLR.calendar <- CoveR::fill.in.calendar(
    stage.calendar  = stage.calendar.SLR,
    filling.stages  = crop.SLR,
    unnamed         = TRUE,
    integer.val     = TRUE,
    strict          = TRUE
  )


  # ----- Step 4: Aggregate SLR by resolution -----

  aggr.SLR <- CoveR::aggregate.by.resolution(
    x            = SLR.calendar,
    year         = focus.year,
    resolution   = resolution,
    FUN          = aggregate.FUN,
    round.digits = 0,
    na.rp        = na.rp,
    return.vec   = TRUE
  )


  # ----- Step 5: Relative dt.erosivity (REI) by resolution -----

  aggr.REI <- CoveR::relative.by.resolution(
    x             = dt.erosivity,
    year          = focus.year,
    resolution    = resolution,
    aggregate.FUN = sum,
    round.digits  = digits.rel,
    na.rp         = na.rp,
    return.vec    = TRUE
  )


  # ----- Step 6: C-factor (resolution-wise and annual) -----

  aggr.Cfac <- CoveR::multiply.by.resolution(
    x            = aggr.SLR / 100,
    y            = aggr.REI,
    resolution   = resolution,
    year         = focus.year,
    round.digits = round.Cfac,
    na.rp        = na.rp
  )

  Cfactor.annual <- round(sum(aggr.Cfac, na.rm = FALSE), round.Cfac)


  # ----- Output -----

  if (extensive.results) {
    result <- list(
      pheno.data.crop    = pheno.data.crop |> unlist(),
      pheno.stage.dates  = pheno.stage.dates,
      stage.calendar     = stage.calendar,
      SLR.calendar       = SLR.calendar,
      SLR.resolution     = aggr.SLR,
      REI.resolution     = aggr.REI,
      Cfactor.resolution = aggr.Cfac,
      Cfactor.annual     = Cfactor.annual
    )
  } else {
    result <- list(
      Cfactor.resolution = aggr.Cfac,
      Cfactor.annual     = Cfactor.annual
    )
  }

  return(result)
}
