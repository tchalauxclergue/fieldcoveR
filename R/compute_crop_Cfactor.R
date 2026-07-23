#' Compute the crop C-factor from Phenological Stages, SLR and erosivity Data
#'
#' Computes the annual and resolution-wise soil loss ratio (SLR)-weighted
#' C-factor (RUSLE-type cover-management factor) for a given crop and year,
#' by combining phenological stage dates, reference SLR values per stage,
#' and rainfall erosivity.values data. Phenological dates can either be used as-is
#' from the reference data or adapted to new start/end dates via
#' \code{\link{adapt.pheno.dates}}.
#'
#' @param ref.pheno.data A data frame containing reference phenological
#'   stage dates for one or more crops/conditions.
#' @param col.ref.pheno,pheno.values Column names and corresponding values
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
#' @param period.focus Character. Either \code{"preparation"} or \code{"end"},
#'   indicating whether \code{year} refers to the first or the last stage.
#'   Passed to \code{\link[CoveR]{stage.calendar.DOY}}.
#' @param pheno.date.format Character. Date format of the phenological
#'   information).
#' @param ref.SLR.data A data frame containing reference SLR (%) values
#'   per phenological stage.
#' @param SLR.cols,SLR.values Column names and corresponding values
#'   used by \code{\link[CoveR]{crop.finder}} to select the relevant row(s)
#'   in \code{ref.SLR.data}.
#' @param erosivity.values A numeric vector of daily rainfall erosivity values for
#'   \code{focus.year}. The number of value should fit with \code{resolution}.
#' @param resolution Character. Temporal resolution used to aggregate SLR,
#'   erosivity.values and C-factor (one of \code{"day"}, \code{"week"},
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
#' @param final.stage.duration Integer. Duration (in days) assigned to the
#'   final stage when adapting phenological dates. Default \code{1L}.
#' @param digits.rel.dur Integer. Number of decimal digits used for relative
#'   erosivity (REI) aggregation and for relative stage duration
#'   adjustments. Default \code{4}.
#' @param digits.Cfac Integer. Number of decimal digits used to round the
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
#' erosivity.values summed per period. The annual C-factor is the sum of all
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
compute.crop.Cfactor <- function(
    year,
    ref.pheno.data,
    col.ref.pheno,
    pheno.values,
    new.stage.start.date = NULL,
    new.stage.end.date   = NULL,
    stage.start          = "SB",
    stage.end            = "H",
    period.focus         = c("harvest", "preparation"),
    pheno.date.format    = "%d-%b",
    ref.SLR.data,
    SLR.cols,
    SLR.values,
    erosivity.values,
    resolution           = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    aggregate.FUN        = mean,
    na.rp                = TRUE,
    round.digits         = 2,
    all.stages           = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages          = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    cover.stages         = c("SB", "P10PrC", "P50PrC", "P75PrC"),
    prep.stages          = c("F"),
    pheno.skip.format    = "n.r.",
    is.cover.crop        = FALSE,
    final.stage.duration   = 1L,
    digits.rel.dur       = 4,
    digits.Cfac          = 2,
    return.format        = "extensive",
    verbose              = TRUE,
    verbose.detailed     = TRUE,
    extensive.results    = FALSE,
    ...
) {

  # ----- Input validation -----

  return.format <- match.arg(return.format, choices = c("extensive", "compiled", "simple"))
  resolution <- match.arg(resolution)
  period.focus <- match.arg(period.focus)

  date.format <- pheno.date.format

  if (missing(ref.pheno.data) || missing(col.ref.pheno) || missing(pheno.values)) {
    stop("'ref.pheno.data', 'col.ref.pheno' and 'pheno.values' must all be supplied.")
  }
  if (missing(ref.SLR.data) || missing(SLR.cols) || missing(SLR.values)) {
    stop("'ref.SLR.data', 'SLR.cols' and 'SLR.values' must all be supplied.")
  }
  if (missing(erosivity.values)) {
    stop("'erosivity.values' must be supplied.")
  }
  if (missing(year)) {
    stop("'year' must be supplied.")
  }

  # ----- Step 1: Phenological stage dates (adapt, reference or cover crop) -----

  if (is.cover.crop && period.focus == "preparation") {
    year <- year - 1L
  }

  no.new.dates <- is.null(new.stage.start.date) || is.null(new.stage.end.date)

  pheno.data.crop <- CoveR::crop.finder(
    data            = ref.pheno.data,
    columns         = col.ref.pheno,
    values          = pheno.values,
    ignore.no.match = TRUE
  )
  # keep only relevant information
  pheno.data.crop <- pheno.data.crop[c(col.ref.pheno, all.stages)]

  # Extract stage dates for verification
  pheno.dates <- pheno.data.crop[all.stages]

  if (is.null(pheno.data.crop) || all(pheno.dates == "") || all(is.na(pheno.dates))) {
    has.no.pheno.dates <- TRUE
  } else {
    has.no.pheno.dates <- FALSE
  }

  # if it is a cover.crop without phenological data
  if (is.cover.crop && has.no.pheno.dates) {

    if (verbose) { message("[STEP 1] Processing cover crop without phenological data") }

    stage.end <- cover.stages[length(cover.stages)]

    if (verbose) message(" > Considering full development (", stage.end, ") over the whole ", year, " year...")

    if (all(all.stages %in% names(pheno.data.crop))) {
      adapted.stages <- paste0("Date.ref_", all.stages)
      names(pheno.data.crop)[which(names(pheno.data.crop) %in% all.stages)] <- adapted.stages
    }
    pheno.stage.dates <- as.Date(
      sprintf("%d-%s", year, c("01-01")),
      format = "%Y-%m-%d"
    )

    names(pheno.stage.dates) <- stage.end

    all.stages <- stage.end

    # the function is currently not able to automatically adapt cover crop without any dates

  } else { # there is phenological data

    if (verbose) message("[STEP 1] Processing crop with phenological data")

    if (no.new.dates) {

      if (verbose) message(" > No new stage dates supplied: using reference phenological dates as-is...")

      pheno.stage.dates <- pheno.data.crop[all.stages]
      pheno.stage.dates <- unlist(pheno.stage.dates)

      # Date format with year
      format.with.year <- sprintf("%s %%Y", date.format)

      # Convert SS and FS string to POSIX
      stage.dates.corr <- as.Date(
        sprintf("%s %d", pheno.stage.dates, year),
        format = format.with.year
      )

      # Verify how many dates the difference is negative
      boundary <- which(diff(stage.dates.corr) < 0)


      if (length(boundary) > 1) { stop( "More than one year boundary detected in stage DOYs.\n Please check the dates in 'ref.pheno.data'." ) }

      if (length(boundary) == 1) {
        assigned.year <- year - 1 # go to the previous year
        prev.idx <- seq_len(boundary) # how many dates should corrected
        # Correct the dates
        stage.dates.corr[prev.idx] <- as.Date(
          paste0(assigned.year, "-", format(stage.dates.corr[prev.idx], "%m-%d")),
          format = "%Y-%m-%d"
        )

        date.format <- "%Y-%m-%d"
      }

      names(stage.dates.corr) <- names(pheno.stage.dates)
      pheno.stage.dates <- stage.dates.corr

      # Correct labels to match 'adapt.pheno.dates' format
      names(pheno.data.crop)[which(names(pheno.data.crop) %in% all.stages)] <- paste0("Date.ref_", all.stages)

    } else {

      if (verbose) message(" > New stage dates supplied: adapting phenological dates...")

      if (is.cover.crop) {
        crop.stages <- cover.stages
      }

      pheno.data.crop <- CoveR::adapt.pheno.dates(
        ref.pheno.data       = ref.pheno.data,
        pheno.columns        = col.ref.pheno,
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
        final.stage.duration = final.stage.duration,
        digits.rel.dur       = digits.rel.dur
      )

      # Select only the new phenological dates
      adapted.stages <- paste0("Date.obs_", all.stages)
      pheno.stage.dates <- pheno.data.crop[adapted.stages]
      names(pheno.stage.dates) <- all.stages

    }
  }

  # we need the correct year for

  # ----- Step 2: Build stage calendar (DOY) -----

  if (verbose) message("[STEP 2] Building the daily calendar of stages...")

  stage.calendar <- CoveR::stage.calendar.DOY(
    stage.dates   = pheno.stage.dates,
    year          = year,
    period.focus  = period.focus,
    stage.labels  = all.stages,
    stage.start   = stage.start,
    stage.end     = stage.end,
    date.format   = "%Y-%m-%d",
    return.year   = TRUE,
    verbose       = verbose
  )

  calendar.stage <- stage.calendar$calendar
  focus.year <- stage.calendar$year
  stage.calendar <- NULL

  # Empty the calendar if the focus is to the previous year for Cover Crop
  if (is.cover.crop && period.focus == "preparation") {
    calendar.stage[calendar.stage == stage.end] <- NA
  }

  # ----- Step 3: Fill calendar with SLR values -----

  if (verbose) message("[STEP 3] Building calendar of SLR...")

  # Extract SLR information from reference
  crop.SLR.ref <- tryCatch(
    expr = {
      CoveR::crop.finder(
        data    = ref.SLR.data,
        columns = SLR.cols,
        values  = SLR.values
      )
    },
    error = function(e) {
      stop("Soil loss ratio information not found in 'ref.SLR.data'. Error: ", conditionMessage(e))
    }
  )

  crop.SLR <- crop.SLR.ref[all.stages]
  crop.SLR <- unlist(crop.SLR)

  calendar.SLR <- CoveR::fill.in.calendar(
    stage.calendar  = calendar.stage,
    filling.stages  = crop.SLR,
    unnamed         = TRUE,
    integer.val     = TRUE,
    strict          = TRUE
  )


  # ----- Step 4: Aggregate SLR by resolution -----

  if (verbose) message("[STEP 4] Aggregating ", resolution, " SLR values...")

  aggr.SLR <- CoveR::aggregate.by.resolution(
    x            = calendar.SLR,
    year         = focus.year,
    resolution   = resolution,
    FUN          = aggregate.FUN,
    round.digits = 0,
    na.rp        = na.rp,
    return.vec   = TRUE
  )


  # ----- Step 5: Relative erosivity.values (REI) by resolution -----

  if (verbose) message("[STEP 5] Aggregating and calculating ", resolution, " REI...")

  aggr.REI <- CoveR::relative.by.resolution(
    x             = erosivity.values,
    year          = focus.year,
    resolution    = resolution,
    aggregate.FUN = sum,
    round.digits  = digits.rel.dur,
    na.rp         = na.rp,
    return.simp   = FALSE
  )

  aggr.Ero <- aggr.REI$aggregated
  aggr.REI <- aggr.REI$relative


  # ----- Step 6: C-factor (resolution-wise and annual) -----

  if (verbose) message("[STEP 5] Calculating ", resolution, " SLR*REI...")

  aggr.Cfac <- CoveR::multiply.by.resolution(
    x            = aggr.SLR / 100,
    y            = aggr.REI,
    resolution   = resolution,
    year         = focus.year,
    round.digits = digits.Cfac,
    na.rp        = na.rp
  )

  if (verbose) message("[STEP 6] Calculating annual C-factor...")

  Cfactor.annual <- round(sum(aggr.Cfac, na.rm = FALSE), digits.Cfac)

  if (verbose) message("...calculation completed")


  # ----- Output -----

  if (return.format %in% c("extensive", "compiled")) {

    information <- c(
      pheno.data.crop,
      aggr.SLR,
      aggr.Ero,
      aggr.REI,
      aggr.Cfac,
      Cfactor.annual
    )
    information <- unlist(information)

    names(information) <- c(
      names(pheno.data.crop),
      paste0("SLR_", names(aggr.SLR)),
      paste0("Ero_", names(aggr.Ero)),
      paste0("REI_", names(aggr.REI)),
      paste0("Cfac.", resolution, "_", names(aggr.Cfac)),
      paste0("Cfac.annual_", focus.year)
    )
  }

  to.return <- switch(
    return.format,
    "extensive" = list(
      information        = information,
      Ref.pheno.dates    = pheno.stage.dates,
      calendar.stage     = calendar.stage,
      calendar.SLR       = calendar.SLR,
      SLR.resolution     = aggr.SLR,
      Ero.resolution     = aggr.Ero,
      REI.resolution     = aggr.REI,
      Cfactor.resolution = aggr.Cfac,
      Cfactor.annual     = Cfactor.annual
    ),
    "compiled" = information,
    "simple" = list(
      Cfactor.resolution = aggr.Cfac,
      Cfactor.annual     = Cfactor.annual
    )
  )

  return(to.return)
}
