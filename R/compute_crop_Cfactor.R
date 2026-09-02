#' Compute a crop's C-factor from phenology, SLR and erosivity
#'
#' @description
#' Computes the RUSLE cover-management factor (C-factor) for a single crop
#' over one year, at a given temporal resolution. For each period, the
#' C-factor is \code{(SLR / 100) * REI}, where \code{SLR} is the soil loss
#' ratio for the phenological stage(s) active in that period, and \code{REI}
#' is the period's share of the year's total rainfall erosivity. The annual
#' C-factor is the sum of all period-wise values.
#'
#' If the crop has no phenological data (and is not a cover crop), the
#' function falls back to a reference annual C-factor from \code{ref.Cfactor}
#' instead of computing one from phenology/SLR/erosivity.
#'
#' @details
#' \strong{Partially observed cycles.} Rescaling the reference calendar needs
#' both ends of the cycle, but observations are often available for only one
#' of them (e.g. the harvest raster covers the parcel but the sowing one does
#' not). In that case the missing end is anchored on the crop's \emph{own}
#' reference date for that stage - \code{stage.start}, or \code{stage.end}
#' (the last of \code{cover.stages} for a cover crop) - and the calendar is
#' rescaled from the one date that was observed. The reference calendar is
#' only used unchanged when neither end was observed, or when the reference
#' date needed to complete the pair is itself missing or marked
#' \code{pheno.skip.format}.
#'
#' @param year Numeric. Reference year phenological dates are anchored to.
#' @param ref.pheno.data data.frame of reference phenological stage dates for
#'   one or more crops.
#' @param col.ref.pheno,pheno.values Column names and matching values used by
#'   \code{\link{crop.finder}} to select the crop's row in \code{ref.pheno.data}.
#' @param new.stage.start.date,new.stage.end.date Optional observed dates for
#'   \code{stage.start}/\code{stage.end}. If both are supplied, the reference
#'   phenological calendar is rescaled to them via
#'   \code{\link{adapt.pheno.dates}}. If only one is supplied, the missing end
#'   of the cycle is anchored on the crop's own reference date for that stage
#'   and the calendar is still rescaled - so a single observation is never
#'   wasted (see \sQuote{Details}). If both are \code{NULL} (default), the
#'   reference dates are used as-is.
#' @param stage.start,stage.end Character. Identifiers of the first and last
#'   phenological stages (default \code{"SB"} and \code{"H"}).
#' @param period.focus Character, \code{"harvest"} or \code{"preparation"}:
#'   which end of the cycle \code{year} anchors to (passed to
#'   \code{\link{stage.calendar.DOY}}).
#' @param pheno.date.format Character. Date format used in
#'   \code{ref.pheno.data} (default \code{"\%d-\%b"}).
#' @param ref.Cfactor data.frame of reference annual C-factor values per crop,
#'   used as a fallback when there is no phenological data.
#' @param col.ref.Cfactor Column name(s) in \code{ref.Cfactor} used to match the
#'   crop (via \code{crop.Cfac.value}).
#' @param crop.Cfac.value Value(s) identifying the crop's row in
#'   \code{ref.Cfactor} (matched against \code{col.ref.Cfactor}).
#' @param col.ref.Cfactor.val Character. Column name in \code{ref.Cfactor}
#'   holding the annual C-factor value (default \code{"Cfactor"}).
#' @param ref.SLR.data data.frame of reference SLR (\%) values per
#'   phenological stage.
#' @param SLR.cols,SLR.values Column names and matching values used by
#'   \code{\link{crop.finder}} to select the crop's row in \code{ref.SLR.data}.
#' @param erosivity.values Named numeric vector of daily rainfall erosivity
#'   values for the target year.
#' @param ref.annual.Cfactor Currently unused.
#' @param resolution Character. Temporal resolution for aggregating SLR,
#'   erosivity and C-factor: one of \code{"day"}, \code{"week"},
#'   \code{"2-week"}, \code{"month"}, \code{"2-month"}, \code{"3-month"},
#'   \code{"4-month"}, \code{"6-month"}, \code{"year"}.
#' @param aggregate.FUN Function used to aggregate SLR values within each
#'   resolution period (default \code{mean}).
#' @param na.rp Logical. Whether missing values are replaced (with \code{0})
#'   during aggregation (default \code{TRUE}).
#' @param all.stages Character vector of all phenological stage identifiers,
#'   in chronological order (default \code{c("F", "SB", "P10PrC", "P50PrC",
#'   "P75PrC", "H")}).
#' @param crop.stages Character vector of stage identifiers making up the
#'   cropping period (used when adapting phenological dates).
#' @param cover.stages Character vector of stage identifiers used for cover
#'   crops without phenological data (in place of \code{crop.stages}/
#'   \code{all.stages}).
#' @param prep.stages Character vector of stage identifiers making up the
#'   soil-preparation period.
#' @param pheno.skip.format Character. Placeholder for a skipped/unobserved
#'   stage in \code{ref.pheno.data} (default \code{"n.r."}).
#' @param is.cover.crop Logical. If \code{TRUE}, the crop is treated as a
#'   cover crop: when no phenological data is available, full-year cover is
#'   assumed instead of falling back to \code{ref.Cfactor} (default
#'   \code{FALSE}).
#' @param management Character or \code{NULL}. Management practice the field is
#'   farmed under (e.g. \code{"conventional"}, \code{"organic"},
#'   \code{"soil conservation"}). Purely descriptive: it is carried into the
#'   returned information next to \code{is.cover.crop}, so that the practice
#'   travels with the C-factor it belongs to, and never changes the
#'   calculation. \code{NULL} (default) leaves it out altogether.
#' @param final.stage.duration Integer. Duration (in days) assigned to the
#'   final stage when adapting phenological dates (default \code{1L}).
#' @param digits.rel.dur Integer. Decimal places for the relative erosivity
#'   (REI) values (default \code{4}).
#' @param digits.Cfac Integer. Decimal places for the resolution-wise and
#'   annual C-factor (default \code{2}).
#' @param return.format Character. Shape of the returned value: one of
#'   \code{"extensive"} (default; all intermediate results), \code{"compiled"}
#'   (a single named vector), or \code{"simple"} (just the C-factor values).
#' @param verbose Logical. If \code{TRUE} (default), prints progress messages
#'   for each step.
#' @param ... Currently unused.
#'
#' @return
#'   Depends on \code{return.format}:
#'   \itemize{
#'     \item \code{"simple"}: a list with \code{Cfactor.resolution} (named
#'       numeric vector, one value per period) and \code{Cfactor.annual}
#'       (single numeric value).
#'     \item \code{"compiled"}: the same information flattened into a single
#'       named numeric vector.
#'     \item \code{"extensive"} (default): a list additionally including the
#'       phenological stage dates/calendar and the SLR/erosivity intermediate
#'       series.
#'   }
#'
#' @seealso \code{\link{adapt.pheno.dates}}, \code{\link{stage.calendar.DOY}},
#'   \code{\link{fill.in.calendar}}, \code{\link{aggregate.by.resolution}},
#'   \code{\link{relative.by.resolution}}, \code{\link{multiply.by.resolution}},
#'   \code{\link{crop.finder}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.crop.Cfactor <- function(
    year,
    # Phenology
    ref.pheno.data,
    col.ref.pheno,
    pheno.values,
    # Adaptation phenology
    new.stage.start.date = NULL,
    new.stage.end.date   = NULL,
    stage.start          = "SB",
    stage.end            = "H",
    period.focus         = c("harvest", "preparation"),
    pheno.date.format    = "%d-%b",
    # Reference C factor
    ref.Cfactor,
    col.ref.Cfactor,
    crop.Cfac.value,
    col.ref.Cfactor.val  = "Cfactor",
    # Soil loss ratio
    ref.SLR.data,
    SLR.cols,
    SLR.values,
    # Erosivity
    erosivity.values,
    ref.annual.Cfactor, # a dataframe
    resolution           = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    # Other arguments
    aggregate.FUN        = mean,
    na.rp                = TRUE,
    all.stages           = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages          = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    cover.stages         = c("SB", "P10PrC", "P50PrC", "P75PrC"),
    prep.stages          = c("F"),
    pheno.skip.format    = "n.r.",
    is.cover.crop        = FALSE,
    management           = NULL,
    final.stage.duration = 1L,
    digits.rel.dur       = 4,
    digits.Cfac          = 2,
    return.format        = "extensive",
    verbose              = TRUE,
    ...
) {

  # ----- Input validation -----
  has.information.crop <- TRUE

  return.format <- match.arg(return.format, choices = c("extensive", "compiled", "simple"))
  resolution <- match.arg(resolution)
  period.focus <- match.arg(period.focus)

  date.format <- pheno.date.format

  if (missing(ref.pheno.data) || missing(col.ref.pheno) || missing(pheno.values)) {
    stop("'ref.pheno.data', 'col.ref.pheno' and 'pheno.values' must all be supplied.")
  }
  if (missing(ref.Cfactor) || missing(col.ref.Cfactor) || missing(crop.Cfac.value)) {
    stop("'ref.Cfactor', 'col.ref.Cfactor' and 'crop.Cfac.value' must all be supplied.")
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

  # if (is.cover.crop && period.focus == "preparation") {
  #   year <- year - 1L
  # }

  no.new.dates <- is.null(new.stage.start.date) || is.null(new.stage.end.date)

  pheno.data.crop <- tryCatch(
    expr = {
      fieldcoveR::crop.finder(
        data            = ref.pheno.data,
        columns         = col.ref.pheno,
        values          = pheno.values,
        ignore.no.match = TRUE
      )
    },
    error = function(e) {
      stop("Failed to find reference phenological data with 'fieldcoveR::ref.pheno.data'. Error: ", conditionMessage(e))
    }
  )

  # keep phenological stages
  pheno.data.crop <- pheno.data.crop[c(col.ref.pheno, all.stages)]
  pheno.dates <- pheno.data.crop[all.stages]

  if (is.null(pheno.data.crop) || all(pheno.dates == "") || all(is.na(pheno.dates))) {
    has.no.pheno.dates <- TRUE
  } else {
    has.no.pheno.dates <- FALSE
  }


  if (!is.cover.crop && has.no.pheno.dates) {
    # no phenological data and not a cover crop

    has.information.crop <- FALSE
    if (verbose) message(" > No phenological information found for this crop...")


  } else if (is.cover.crop && has.no.pheno.dates) {
    # if it is a cover.crop without phenological data
    has.information.crop <- FALSE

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


  } else {
    # there is phenological data

    if (verbose) message("[STEP 1] Processing crop with phenological data")

    # Only one of the two observed dates available? Anchor the missing end of
    # the cycle on this crop's own reference date for that stage, so that a
    # single observation still rescales the calendar instead of being dropped.
    if (xor(is.null(new.stage.start.date), is.null(new.stage.end.date))) {

      # cover crops end their cycle on the last cover stage, not on 'stage.end'
      stage.end.eff <- if (is.cover.crop) { cover.stages[[length(cover.stages)]] } else { stage.end }
      missing.stage <- if (is.null(new.stage.start.date)) { stage.start } else { stage.end.eff }

      ref.date <- if (missing.stage %in% names(pheno.data.crop)) {
        unname(unlist(pheno.data.crop[[missing.stage]])[1])
      } else {
        NA
      }

      if (!is.na(ref.date) && !ref.date %in% c("", pheno.skip.format)) {

        if (is.null(new.stage.start.date)) {
          new.stage.start.date <- ref.date
        } else {
          new.stage.end.date <- ref.date
        }

        if (verbose) {
          message(" > No observed '", missing.stage, "' date: using the reference one (", ref.date, ")")
        }

        # the pair is complete again, so the calendar can still be adapted
        no.new.dates <- FALSE

      } else {
        if (verbose) {
          message(" > Only one observed date, and no usable reference date for '", missing.stage,
                  "'. Using the reference calendar as-is...")
        }
      }
    }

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
        stage.end <- cover.stages[length(cover.stages)]
      }

      pheno.data.crop <- tryCatch(
        expr = {
          fieldcoveR::adapt.pheno.dates(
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
            digits.rel.dur       = digits.rel.dur,
            is.cover.crop        = is.cover.crop
          )
        },
        error = function(e) {
          stop("Failed to adapt phenological stage with 'fieldcoveR::adapt.pheno.dates'. Error: ", conditionMessage(e))
        }
      )

      # Select only the new phenological dates
      adapted.stages <- paste0("Date.obs_", all.stages)
      pheno.stage.dates <- pheno.data.crop[adapted.stages]
      names(pheno.stage.dates) <- all.stages
    }
  }


  # ----- Step 2: Build stage calendar (DOY) -----

  if (has.information.crop) {

    if (verbose) message("[STEP 2] Building the daily calendar of stages...")

    stage.calendar <- tryCatch(
      expr = {
        fieldcoveR::stage.calendar.DOY(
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
      },
      error = function(e) {
        stop("Failed to generate calendar phenological stages with 'fieldcoveR::stage.calendar.DOY'. Error: ", conditionMessage(e))
      }
    )

    calendar.stage <- stage.calendar$calendar
    focus.year <- stage.calendar$year
    stage.calendar <- NULL # save memory

    # Empty the calendar if the focus is to the previous year for Cover Crop
    if (is.cover.crop && period.focus == "preparation") {
      calendar.stage[calendar.stage == stage.end] <- NA
    }


    # ----- Step 3: Fill calendar with SLR values -----

    if (verbose) message("[STEP 3] Building calendar of SLR...")

    # Extract SLR information from reference
    crop.SLR.ref <- tryCatch(
      expr = {
        fieldcoveR::crop.finder(
          data    = ref.SLR.data,
          columns = SLR.cols,
          values  = SLR.values,
          ignore.no.match = FALSE,
        )
      },
      error = function(e) {
        stop("Failed to find soil loss ratio information not found in 'ref.SLR.data'. Error: ", conditionMessage(e))
      }
    )

    # Extract stages SLR values
    crop.SLR <- unlist(crop.SLR.ref[all.stages])

    calendar.SLR <- tryCatch(
      expr = {
        fieldcoveR::fill.in.calendar(
          stage.calendar  = calendar.stage,
          filling.stages  = crop.SLR,
          unnamed         = TRUE,
          integer.val     = TRUE,
          strict          = TRUE
        )
      },
      error = function(e) {
        stop("Failed to built SLR calendar with 'fieldcoveR::fill.in.calendar'. Error: ", conditionMessage(e))
      }
    )

    # ----- Step 4: Aggregate SLR by resolution -----

    if (verbose) message("[STEP 4] Aggregating ", resolution, " SLR values...")

    aggr.SLR <- tryCatch(
      expr = {
        fieldcoveR::aggregate.by.resolution(
          x            = calendar.SLR,
          year         = focus.year,
          resolution   = resolution,
          FUN          = aggregate.FUN,
          round.digits = 0,
          na.rp        = na.rp,
          return.vec   = TRUE
        )
      },
      error = function(e) {
        stop("Failed to aggregate SLR calendar with 'fieldcoveR::aggregate.by.resolution'. Error: ", conditionMessage(e))
      }
    )

    # test the SLR value to know if it is a ratio or percentage
    if (any(aggr.SLR >= 1)) {
      SLR.ratio <- 100
    } else {
      SLR.ratio <- 1
    }

  } else {
    if (verbose) message(" ...there is no data phenological and SLR data for this crop. Skipping SLR calendar building and calculation...")
    focus.year <- year - if (period.focus == "preparation") {1L} else {0L}
  }


  # ----- Step 5: Relative erosivity.values (REI) by resolution -----
  if (!has.information.crop) {
    if (verbose) message("[STEP 2] Aggregating and calculating ", resolution, " REI...")
  } else {
    if (verbose) message("[STEP 5] Aggregating and calculating ", resolution, " REI...")
  }

  aggr.REI <- tryCatch(
    expr = {
      fieldcoveR::relative.by.resolution(
        x             = erosivity.values,
        year          = focus.year,
        resolution    = resolution,
        aggregate.FUN = sum,
        round.digits  = digits.rel.dur,
        na.rp         = na.rp,
        return.simp   = FALSE
      )
    },
    error = function(e) {
      stop("Failed to aggregate erosivity and calculate REI data with 'fieldcoveR::relative.by.resolution'. Error: ", conditionMessage(e))
    }
  )

  aggr.Ero <- aggr.REI$aggregated
  aggr.REI <- aggr.REI$relative


  # ----- Step 6: C-factor (resolution-wise and annual) -----
  if (has.information.crop) {
    if (verbose) message("[STEP 5] Calculating ", resolution, " SLR x REI...")

    aggr.Cfac <- tryCatch(
      expr = {
        fieldcoveR::multiply.by.resolution(
          x            = aggr.SLR / SLR.ratio,
          y            = aggr.REI,
          resolution   = resolution,
          year         = focus.year,
          round.digits = digits.Cfac,
          na.rp        = na.rp
        )
      },
      error = function(e) {
        stop("Failed to calculate '", resolution,"' SLR x REI with 'fieldcoveR::multiply.by.resolution'. Error: ", conditionMessage(e))
      }
    )

    if (verbose) message("[STEP 6] Calculating annual C-factor...")

    Cfactor.annual <- round(sum(aggr.Cfac, na.rm = FALSE), digits.Cfac)

  } else {

    if (verbose) message("[STEP 3] Looking for reference annual C-factor...")

    if (!missing(ref.Cfactor)) {

      Cfactor.annual.crop <- tryCatch(
        expr = {
          unlist(fieldcoveR::crop.finder(
            data            = ref.Cfactor,
            columns         = col.ref.Cfactor,
            values          = crop.Cfac.value, # should be extracted from crop information
            ignore.no.match = TRUE
          ))
        },
        error = function(e) {
          stop("Failed to find reference C-factor with 'fieldcoveR::crop.finder'. Error: ", conditionMessage(e))
        }
      )
      Cfactor.annual <- Cfactor.annual.crop[col.ref.Cfactor.val]

      if (is.null(Cfactor.annual.crop)) {
        if (verbose) {message("...no reference annual C-factor found")}
        Cfactor.annual <- NA
      }
    } else {
      if (verbose) message(" ...no reference annual C-factor provided. Skipped")
    }
  }


  if (verbose) message("...calculation completed")

  names(Cfactor.annual) <- paste0("Cfac.annual_", focus.year)

  # ----- Output -----
  if (has.information.crop) {

    if (return.format %in% c("extensive", "compiled")) {

      information <- unlist(c(
        pheno.data.crop,
        crop.Cfac.value,
        is.cover.crop,
        management,
        aggr.SLR,
        aggr.Ero,
        aggr.REI,
        aggr.Cfac,
        Cfactor.annual
      ))

      names(information) <- c(
        names(pheno.data.crop),
        col.ref.Cfactor,
        "is.cover.crop",
        # 'management' is dropped from 'information' by 'unlist()' above when
        # it is NULL, so its name must be conditional in the very same way.
        if (!is.null(management)) { "management" },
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
  } else {

    if (return.format %in% c("extensive", "compiled")) {
        # Without phenology adaptation and annual C-factor
        information <- unlist(c(
          crop.Cfac.value,
          is.cover.crop,
          management,
          aggr.Ero,
          aggr.REI,
          Cfactor.annual
        ))

        names(information) <- c(
          col.ref.Cfactor,
          "is.cover.crop",
          if (!is.null(management)) { "management" },
          paste0("Ero_", names(aggr.Ero)),
          paste0("REI_", names(aggr.REI)),
          paste0("Cfac.annual_", focus.year)
        )
    }

    to.return <- switch(
      return.format,
      "extensive" = list(
        information        = information,
        Crop               = crop.Cfac.value,
        Ero.resolution     = aggr.Ero,
        REI.resolution     = aggr.REI,
        Cfactor.annual     = Cfactor.annual
      ),
      "compiled" = information,
      "simple" = list(
        Cfactor.annual     = Cfactor.annual
      )
    )
  }

  return(to.return)
}
