#' Compute the C-factor for one crop on one field
#'
#' @description
#' Computes the RUSLE C-factor for a single crop grown on a single parcel
#' during a given year, orchestrating: (1) crop identification in
#' \code{df.dictionary}; (2) retrieval of reference phenological stage dates,
#' optionally refined using observed phenology rasters (e.g. JKI PHASE data);
#' (3) extraction of rainfall erosivity from raster time series; and
#' (4) the final C-factor computation via \code{\link{compute.crop.Cfactor}}.
#'
#' @details
#' For overwintering crops with \code{period.focus = "preparation"}, the
#' previous calendar year is automatically used for the "preparation" stage's
#' phenology raster, so that the full crop cycle is captured.
#'
#' \strong{Missing observed phenology.} Refining the reference calendar with
#' observed dates is best-effort: if a stage's phenology raster cannot be
#' found, the stage is simply left out instead of aborting the crop. Since
#' rescaling needs \emph{both} ends of the cycle, the crop then keeps its
#' reference stage dates as-is whenever either stage is missing (no raster
#' found, or a \code{NaN}/\code{Na} raster value over the parcel). Each
#' missing raster is recorded in the returned object's \code{"error.log"}
#' attribute, and reported as a message when \code{verbose = TRUE}.
#'
#' @param year Numeric. Calendar year to compute the C-factor for.
#' @param field.id Character. Unique parcel identifier, used only to label
#'   the output.
#' @param v.parcel A \code{SpatVector} representing the target parcel
#'   (a single feature).
#' @param target.crop Vector identifying the crop, matched against
#'   \code{col.dictionary} in \code{df.dictionary}.
#' @param management Character or \code{NULL}. Management practice the field is
#'   farmed under (e.g. \code{"conventional"}, \code{"organic"},
#'   \code{"soil conservation"}). Handed to \code{\link{compute.crop.Cfactor}},
#'   which carries it into the returned row so that the practice travels with
#'   the C-factor it belongs to. It never changes the calculation.
#'   \code{NULL} (default) leaves it out altogether.
#' @param is.cover.crop Logical. Initial cover-crop guess; immediately
#'   overwritten from \code{df.dictionary} once the crop is identified
#'   (default \code{FALSE}).
#' @param period.focus Character, \code{"harvest"} (default) or
#'   \code{"preparation"}: which end of the cycle \code{year} anchors to, and
#'   (for overwintering crops) which year is used for erosivity/phenology.
#' @param resolution Character. Temporal resolution for the C-factor, one of
#'   \code{"day"}, \code{"week"}, \code{"2-week"}, \code{"month"},
#'   \code{"2-month"}, \code{"3-month"}, \code{"4-month"}, \code{"6-month"},
#'   \code{"year"}.
#' @param df.dictionary data.frame used to identify \code{target.crop}.
#' @param col.dictionary Character vector of column names in
#'   \code{df.dictionary} used for crop matching.
#' @param col.dictionary.is.cov Character. Column in \code{df.dictionary}
#'   giving cover-crop status (default \code{"is_cover_crop"}).
#' @param col.dictionary.is.ovwint Character. Column in \code{df.dictionary}
#'   giving overwintering status (default \code{"Overwintering"}).
#' @param target.info Optional named vector: the crop's already-matched row
#'   in \code{df.dictionary} (as returned by \code{\link{crop.finder}}). If
#'   supplied, the \code{df.dictionary} lookup is skipped entirely - useful
#'   when the caller has already looked up the same crop (e.g. to prepare
#'   \code{SLR.values}) and wants to avoid matching it twice.
#' @param ref.Cfactor data.frame of reference annual C-factor values,
#'   used as a fallback when the crop has no phenological data.
#' @param col.ref.Cfactor Character. Column name in \code{df.dictionary}
#'   (via \code{target.crop}) used to match \code{ref.Cfactor}.
#' @param col.ref.Cfactor.val Character. Column in \code{ref.Cfactor} holding
#'   the annual C-factor value (default \code{"Cfactor"}).
#' @param ref.pheno.data data.frame of reference phenological stage dates.
#'   Required unless the crop is a cover crop.
#' @param col.ref.pheno Character vector of column names in
#'   \code{ref.pheno.data} used for crop matching.
#' @param pheno.date.format Character. Date format used in
#'   \code{ref.pheno.data} (default \code{"\%d-\%b"}).
#' @param path.to.new.pheno Character. Directory of observed phenology raster
#'   files. Ignored if \code{r.new.pheno} is supplied.
#' @param new.pheno.stage.codes Named numeric vector with elements
#'   \code{"preparation"} and \code{"harvest"}: the stage codes identifying
#'   start/end phenology rasters.
#' @param new.pheno.stage.pattern Optional named character vector with
#'   elements \code{"preparation"} and \code{"harvest"} giving custom file-name
#'   patterns for the phenology rasters. If \code{NULL} (default), patterns
#'   are generated from \code{new.pheno.stage.codes} and the crop's label.
#' @param r.new.pheno Optional named list of pre-loaded \code{SpatRaster}
#'   phenology rasters, with elements \code{"preparation"} and
#'   \code{"harvest"}. Takes precedence over \code{path.to.new.pheno}.
#' @param ref.new.pheno.data data.frame linking crops to their observed
#'   phenology raster label. Required for phenological adaptation.
#' @param col.new.pheno Character vector of column names in
#'   \code{ref.new.pheno.data} used for crop matching.
#' @param col.new.pheno.val Character. Column in \code{ref.new.pheno.data}
#'   giving the crop label used in raster file names.
#' @param path.erosivity.data Character. Directory of erosivity raster files.
#'   Required unless \code{r.erosivity.data} is supplied.
#' @param r.erosivity.data Optional named list of pre-loaded erosivity
#'   \code{SpatRaster} objects, named by the erosivity date patterns.
#' @param erosivity.values Optional named numeric vector of already-extracted
#'   period-wise erosivity values for this parcel (as returned by
#'   \code{\link{get.parcel.erosivity}}). If supplied, erosivity raster
#'   loading/extraction (raster loading, clipping, summarising) is skipped
#'   entirely - useful when calling this function repeatedly for multiple
#'   crops on the same parcel, since erosivity only depends on the parcel,
#'   not the crop.
#' @param resolution.erosivity Character or \code{NULL}. Temporal resolution
#'   of the erosivity data; defaults to \code{resolution} if \code{NULL}.
#' @param erosivity.pattern Character vector of date patterns used to find
#'   erosivity raster files. Auto-generated from \code{resolution.erosivity}
#'   and the target year if \code{NULL}.
#' @param erosivity.sep Currently unused.
#' @param ref.SLR.data data.frame of reference Soil Loss Ratio (SLR) values.
#' @param col.SLR Character vector of column names in \code{ref.SLR.data} used
#'   for crop/management matching.
#' @param SLR.values Optional named vector of additional SLR matching values
#'   (e.g. cultivation type, previous crop), merged with the crop's
#'   \code{df.dictionary} row.
#' @param stage.start,stage.end Character. Identifiers of the first and last
#'   phenological stages (default \code{"SB"} and \code{"H"}).
#' @param all.stages Character vector of all phenological stage identifiers
#'   (default \code{c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H")}).
#' @param crop.stages Character vector of stage identifiers for active crop
#'   growth.
#' @param cover.stages Character vector of stage identifiers for cover-crop
#'   growth.
#' @param prep.stages Character vector of stage identifiers for soil
#'   preparation (default \code{c("F")}).
#' @param final.stage.duration Integer. Duration (in days) assigned to the
#'   final stage (default \code{1L}).
#' @param pheno.skip.format Character. Placeholder for a missing phenological
#'   stage date (default \code{"n.r."}).
#' @param na.rp Logical. Whether missing aggregated values are replaced
#'   (default \code{TRUE}).
#' @param round.digits Integer. Decimal places for SLR aggregation (default
#'   \code{2}).
#' @param digits.rel.dur Integer. Decimal places for relative erosivity
#'   (REI) values (default \code{4}).
#' @param digits.erosivity Integer. Decimal places for extracted erosivity
#'   values (default \code{0}).
#' @param digits.Cfac Integer. Decimal places for the final C-factor (default
#'   \code{2}).
#' @param save.dir Character or \code{NULL}. Directory used to cache
#'   reprojected phenology/erosivity rasters. If \code{NULL}, no caching.
#' @param r.file.format Character. Raster file extension (default \code{".tif"}).
#' @param skip.validation Currently unused.
#' @param verbose Logical. If \code{TRUE} (default), prints step-level
#'   progress messages.
#' @param verbose.detailed Logical. If \code{TRUE}, prints detailed messages
#'   within each step (default \code{FALSE}).
#' @param verbose.inner Logical. If \code{TRUE}, passed as \code{verbose} to
#'   internal \code{fieldcoveR} calls (default \code{FALSE}).
#' @param ... Additional arguments passed to
#'   \code{\link{get.parcel.pheno.date}} and \code{\link{get.parcel.erosivity}}.
#'
#' @return
#'   A named character vector combining the parcel ID, crop identity, year,
#'   resolution, and the phenological/erosivity/SLR/C-factor values from
#'   \code{\link{compute.crop.Cfactor}}. Carries a \code{"error.log"}
#'   attribute (non-fatal issues encountered, or \code{NULL}).
#'
#' @seealso \code{\link{compute.crop.Cfactor}}, \code{\link{crop.finder}},
#'   \code{\link{get.parcel.erosivity}}, \code{\link{get.or.cache.raster}},
#'   \code{\link{get.parcel.pheno.date}}
#'
#' @examples
#' \dontrun{
#' result <- compute.field.crop.Cfactor(
#'   year                  = 2022,
#'   field.id              = "DEBYLI8648000009",
#'   v.parcel              = v.parcel,
#'   target.crop           = c(115, "Winter wheat (soft wheat)"),
#'   resolution            = "month",
#'   df.dictionary         = df.dictionary,
#'   col.dictionary        = c("Nutzung_code", "Nutzung_besch"),
#'   ref.Cfactor           = ref.Cfactor,
#'   col.ref.Cfactor       = "Fruchtart",
#'   ref.pheno.data        = ref.pheno.data,
#'   col.ref.pheno         = c("Group", "Category", "Crop"),
#'   ref.new.pheno.data    = ref.new.pheno.data,
#'   col.new.pheno         = c("Group", "Category", "Crop"),
#'   path.to.new.pheno     = path.to.new.pheno,
#'   col.new.pheno.val     = "Code",
#'   new.pheno.stage.codes = c(preparation = 10, harvest = 24),
#'   path.erosivity.data   = path.erosivity.data,
#'   ref.SLR.data          = ref.SLR.data,
#'   col.SLR               = c("Group", "Cultivation_type", "Previous_crop"),
#'   SLR.values            = c("Cultivation_type" = "conventional",
#'                              "Previous_crop" = ""),
#'   save.dir              = "path/to/cache"
#' )
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.field.crop.Cfactor <- function(
    year,
    field.id,
    v.parcel,
    target.crop,
    management               = NULL,
    is.cover.crop            = FALSE,
    period.focus             = c("harvest", "preparation"),
    resolution               = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    # dictionary
    df.dictionary,
    col.dictionary,
    col.dictionary.is.cov    = "is_cover_crop",
    col.dictionary.is.ovwint = "Overwintering",
    target.info              = NULL,
    # Reference C-factor
    ref.Cfactor,
    col.ref.Cfactor,
    col.ref.Cfactor.val      = "Cfactor",
    # Phenological data
    ref.pheno.data,
    col.ref.pheno,
    pheno.date.format        = "%d-%b",
    # New phenology
    path.to.new.pheno,
    new.pheno.stage.codes,
    new.pheno.stage.pattern  = NULL,
    r.new.pheno              = NULL,
    ref.new.pheno.data,
    col.new.pheno,
    col.new.pheno.val,
    # Erosivity
    path.erosivity.data      = NULL,
    r.erosivity.data         = NULL,
    erosivity.values         = NULL,
    resolution.erosivity     = NULL,
    erosivity.pattern        = NULL,
    erosivity.sep            = "_",
    # soil loss ratio
    ref.SLR.data,
    col.SLR,
    SLR.values               = NULL,
    # Phenological stages
    stage.start              = "SB",
    stage.end                = "H",
    all.stages               = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages              = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    cover.stages             = c("SB", "P10PrC", "P50PrC", "P75PrC"),
    prep.stages              = c("F"),
    final.stage.duration     = 1L,
    pheno.skip.format        = "n.r.",
    na.rp                    = TRUE,
    # number handling
    round.digits             = 2,
    digits.rel.dur           = 4,
    digits.erosivity         = 0,
    digits.Cfac              = 2,
    save.dir                 = NULL,
    r.file.format            = ".tif",
    skip.validation          = FALSE,
    verbose                  = TRUE,
    verbose.detailed         = FALSE,
    verbose.inner            = FALSE,
    ...
) {

  # ===========================================================================
  # SECTION 1: INPUT VALIDATION
  # ===========================================================================

  error.log <- character()

  has.new.ref.pheno.data <- !is.null(r.new.pheno) || !is.null(path.to.new.pheno)

  # Validate resolution
  resolution <- match.arg(resolution)
  # Validate period.focus
  period.focus <- match.arg(period.focus)

  # ===========================================================================
  # SECTION 2: STEP 1 - REFERENCE CROP INFORMATION
  # ===========================================================================

  if (!is.null(target.info)) {

    if (verbose) {
      message("\n[STEP 1] Using pre-matched crop information (df.dictionary lookup skipped)")
    }

  } else {

    if (verbose) {
      message("\n[STEP 1] Looking for crop in df.dictionary")
    }

    target.info <- tryCatch(
      expr = {
        unlist(fieldcoveR::crop.finder(
          data    = df.dictionary,
          columns = col.dictionary,
          values  = target.crop
        ))
      },
      error = function(e) {
        stop("Crop '", paste(target.crop, collapse = " - "), "' not found in df.dictionary. ",
             "Error: ", conditionMessage(e))
      }
    )
  }

  # Extract cover crop and overwintering status
  is.cover.crop <- as.logical(target.info[[col.dictionary.is.cov]])
  is.overwintering <- as.logical(target.info[[col.dictionary.is.ovwint]])

  # Validate extracted values
  if (is.na(is.cover.crop)) {
    error.log <- c(error.log, "Cover crop status is NA; defaulting to FALSE")
    is.cover.crop <- FALSE
  }
  if (is.na(is.overwintering)) {
    error.log <- c(error.log, "Overwintering status is NA; defaulting to FALSE")
    is.overwintering <- FALSE
  }

  if (verbose.detailed) {
    message("   ...crop found: ", paste(target.info[col.dictionary], collapse = "-"),
            " | Cover crop: ", is.cover.crop, " | Overwintering: ", is.overwintering)
  }


  # ===========================================================================
  # SECTION 3: STEP 2 - PHENOLOGICAL INFORMATION
  # ===========================================================================

  if (verbose) {
    message("\n[STEP 2] Looking for crop phenological information")
  }

  pheno.data.target <- tryCatch(
    expr = {
      unlist(fieldcoveR::crop.finder(
        data            = ref.pheno.data,
        columns         = col.ref.pheno,
        values          = target.info[col.ref.pheno],
        ignore.no.match = TRUE
      ))
    },
    error = function(e) {
      if (is.cover.crop) {
        if (verbose.detailed) {
          message("   <!> Cover crop: no phenological data retrieved (as expected)")
        }
        return(NULL)
      } else {
        stop("Phenological data not found. Error: ", conditionMessage(e))
      }
    }
  )

  # Extract phenological values with robust handling
  if (!is.null(pheno.data.target)) {
    pheno.data.target <- pheno.data.target[c(col.ref.pheno, all.stages)]
    pheno.values <- pheno.data.target[col.ref.pheno]
    if (verbose.detailed) {
      message("   ...phenological data retrieved for: ", paste(pheno.values, collapse = " | "))
    }
  } else {
    # no phenological data
    pheno.values <- rep("", times = length(col.ref.pheno))
    names(pheno.values) <- col.ref.pheno
    if (verbose.detailed) {
      if (is.cover.crop) {
        message("   ...no phenological data retrieved (cover crop)")
      } else {
        message("   ...no phenological data retrieved")
      }
    }
  }


  # ===========================================================================
  # SECTION 4: STEP 2B - ADAPT PHENOLOGY WITH OBSERVED DATA (OPTIONAL)
  # ===========================================================================

  new.pheno.dates <- NULL

  # Get parcel CRS for raster operations
  ref.info <- terra::crs(v.parcel, describe = TRUE)
  ref.epsg.code <- paste0(ref.info$authority, ref.info$code)

  # Check if new phenology adaptation should proceed
  has.new.pheno.config <- !is.null(ref.new.pheno.data) &&
    !is.null(col.new.pheno) &&
    length(pheno.values) > 0 &&
    !all(pheno.values == "")


  if (has.new.ref.pheno.data && has.new.pheno.config) {
    # When has phenological data and possibility for phenological information

    if (verbose) { message("\n[STEP 2B] Looking for new phenological stage dates") }

    # Get phenological information from 'ref.new.pheno.data'
    new.pheno.data.target <- tryCatch(
      expr = {
        unlist(fieldcoveR::crop.finder(
          data            = ref.new.pheno.data,
          columns         = col.new.pheno,
          values          = target.info[col.new.pheno],
          ignore.no.match = TRUE
        ))
      },
      error = function(e) {
        if (verbose.detailed) {
          message("   <!> No match in 'ref.new.pheno.data': ", conditionMessage(e))
        }
        return(NULL)
      }
    )


    if ( !is.null(new.pheno.data.target) && (!is.null(r.new.pheno) || !is.null(path.to.new.pheno)) ) {
      # If phenological information was retrieved and access to new phenological is provided

      if (verbose.detailed) {
        message("   ...searching for phenology stages '", names(new.pheno.stage.codes)[[1]], "' (code: ", new.pheno.stage.codes[[1]], ") and '",
                names(new.pheno.stage.codes)[[2]], "' (code: ", new.pheno.stage.codes[[2]], ")...")
      }

      # Extract crop label for raster file matching
      new.pheno.label <- new.pheno.data.target[col.new.pheno.val]

      # Process each phenological stage
      new.pheno.dates <- list()

      # stage.name <- names(new.pheno.stage.codes)[[1]]
      for (stage.name in names(new.pheno.stage.codes)) {

        if (verbose.detailed) {
          message("   ...processing '", stage.name, "' stage in ", year - if (is.overwintering) {1L} else {0L},"...")
        }

        # Reset between stages: a raster left over from the previous stage must
        # never be silently reused when this stage's raster cannot be retrieved.
        r.pheno <- NULL

        # Determine which phenology raster source to use
        if ( !is.null(r.new.pheno) ) {
          # Use pre-loaded raster
          if ( !stage.name %in% names(r.new.pheno) ) {
            stop("r.new.pheno is missing element '", stage.name, "'")
          }
          r.pheno <- r.new.pheno[[stage.name]]

        } else if ( !is.null(path.to.new.pheno) ) {
          # Use the path to access to the rasterspath
          if ( is.null(new.pheno.stage.pattern) ) {
            # Auto-generate file pattern (considering overwintering character of the crop)
            pheno.y.corr <- if (stage.name == "preparation" && is.overwintering) {1L} else {0L}

            pattern <- unlist(c(new.pheno.label, new.pheno.stage.codes[[stage.name]], year - pheno.y.corr))
          } else {
            # Use provided pattern
            pattern <- new.pheno.stage.pattern[stage.name]
          }

          r.pheno <- tryCatch(
            expr = {suppressMessages(
              fieldcoveR::get.or.cache.raster(
                patterns         = pattern,
                path.to.raw      = path.to.new.pheno,
                file.format      = r.file.format,
                ref              = v.parcel,
                epsg.code        = ref.epsg.code,
                save.dir         = save.dir,
                cache.subdir     = "fieldcoveR/Phenology",
                label            = stage.name,
                verbose          = verbose,
                verbose.detailed = verbose.inner
              )
            )
            },
            error = function(e) {
              # A missing phenology raster is not fatal: the crop simply keeps
              # its reference stage dates. The adaptation below only happens
              # when BOTH stages could be retrieved.
              error.log <- c(
                error.log,
                paste0("No phenology raster for the '", stage.name, "' stage (pattern '",
                       paste(pattern, collapse = " | "), "'): ", conditionMessage(e))
              )

              if (verbose) {
                message("   <!> No phenology raster found for the '", stage.name,
                        "' stage with pattern '", paste(pattern, collapse = " | "),
                        "'. Keeping the reference dates for this crop")
              }

              return(NULL)
            }
          )
        }

        # No raster for this stage: leave it out of 'new.pheno.dates' entirely
        if (is.null(r.pheno)) {
          new.pheno.dates[[stage.name]] <- NULL
          next
        }

        # Extract phenological date from raster
        new.pheno.dates[[stage.name]] <- tryCatch(
          expr = {suppressMessages(
            fieldcoveR::get.parcel.pheno.date(
              r.pheno        = r.pheno,
              v.parcel       = v.parcel,
              year           = year,
              date.to.format = pheno.date.format,
              skip.crs       = TRUE,
              verbose        = verbose.inner,
              ...
            )$calendar.date
          )},
          error = function(e) {
            stop("Failed to extract phenological date for '", stage.name,
                 "' stage. Error: ", conditionMessage(e))
          }
        )



        if (new.pheno.dates[[stage.name]] == "NaN" || new.pheno.dates[[stage.name]] == "Na") {
          new.pheno.dates[[stage.name]] <- NULL
          if (verbose) {
            message("   ...date extracted but is NaN/Na. Configuration incomplete. Skipping adaptation")
          }

        } else {
          if (verbose.detailed) {
            message("   ...date extracted: ", new.pheno.dates[[stage.name]])
          }
        }
      }

      if (verbose.detailed && length(new.pheno.dates) >= 2) {
        message("   ...new phenological dates: '",
                names(new.pheno.dates)[[1]], "' = ", new.pheno.dates[[1]], " | '",
                names(new.pheno.dates)[[2]], "' = ", new.pheno.dates[[2]])
      }

    } else {
      if (verbose.detailed) {
        if (is.null(new.pheno.data.target)) {
          message("   <!> No match in 'ref.new.pheno.data'. Phenological adaptation skipped")
        } else if (is.null(r.new.pheno) || is.null(path.to.new.pheno)) {
          message("Although matching new pheno data was retrieved, either 'r.new.pheno' or 'path.to.new.pheno' must be provided. Phenological adaptation skipped")
        }
      }
    }
    if (verbose && length(new.pheno.dates) >= 2) {
      message("   ...new phenological dates sucessfully extracted")
    }

  } else {
    if (verbose.detailed && has.new.ref.pheno.data) {
      message("   <!> New phenology data available but phenology information incomplete. Skipping adaptation")
    }
  }

  # ===========================================================================
  # SECTION 5: STEP 3 - EROSIVITY EXTRACTION
  # ===========================================================================

  if (verbose) {
    message("\n[STEP 3] Extracting erosivity information")
  }

  # Determine target year for erosivity

  if (period.focus == "preparation") {
    year.focus <- as.integer(year - 1L)
    if (verbose.detailed) { message("   ...'preparation' focus: using '", year.focus, "' for erosivity") }
  } else {
    year.focus <- as.integer(year)
    if (verbose.detailed) { message("   ...'harvest' focus: using '", year.focus, "' for erosivity") }
  }

  if (!is.null(erosivity.values)) {

    # Erosivity already extracted by the caller (e.g. once per field, reused
    # across crops) - skip raster loading/extraction entirely.
    if (verbose.detailed) {
      message("   ...using pre-computed erosivity values (n = ", length(erosivity.values), ")")
    }

  } else {

    # Determine erosivity temporal resolution
    if (is.null(resolution.erosivity)) {
      resolution.erosivity <- resolution
      if (verbose.detailed) { message("   <!> No 'resolution.erosivity' provided. Using 'resolution' = '", resolution, "'") }
    }

    # Generate erosivity date patterns
    if (is.null(erosivity.pattern)) {

      if (verbose.detailed) {
        message("   ...generating date patterns for erosivity resolution '",
                resolution.erosivity, "'...")
      }

      erosivity.pattern <- tryCatch(
        expr = {
          unlist(generate.date.patterns(
            year       = year.focus,
            resolution = resolution.erosivity,
            verbose    = verbose.detailed
          ))
        },
        error = function(e) {
          stop("Failed to generate erosivity date patterns. Error: ", conditionMessage(e))
        }
      )

      if (verbose.detailed) {
        message("   ...generated ", length(unlist(erosivity.pattern)),
                " date patterns")
      }
    }

    # Load or validate erosivity rasters
    if (is.null(r.erosivity.data)) {

      if (verbose.detailed) {
        message("   ...loading erosivity rasters from path: ", path.erosivity.data)
      }

      # Load each erosivity raster
      r.erosivity.data <- stats::setNames(lapply(erosivity.pattern, function(x) {
        tryCatch(
          expr = {suppressMessages(
        fieldcoveR::get.or.cache.raster(
          patterns         = x,
          path.to.raw      = path.erosivity.data,
          file.format      = r.file.format,
          ref              = v.parcel,
          epsg.code        = ref.epsg.code,
          save.dir         = save.dir,
          cache.subdir     = "fieldcoveR/Erosivity",
          verbose          = verbose,
          verbose.detailed = verbose.detailed
        )
          )},
        error = function(e) {
          warning("Could not retrieve all erosivity rasters. Error: ", conditionMessage(e), call. = FALSE)
          return(NULL)
        }
        )
      }),
      nm = erosivity.pattern)

      if (verbose.detailed) {
        message("   ...erosivity rasters loaded")
      }

    } else {

      # Validate provided erosivity data
      if (length(r.erosivity.data) != length(erosivity.pattern)) {
        stop("Length mismatch: 'r.erosivity.data' has ", length(r.erosivity.data),
             " elements but expected ", length(erosivity.pattern),
             " for resolution '", resolution.erosivity, "'")
      }

      missing.names <- setdiff(erosivity.pattern, names(r.erosivity.data))

      if (length(missing.names) > 0) {
        stop("'r.erosivity.data' is missing expected names: ", paste(missing.names, collapse = ", "))
      }

      if (verbose.detailed) { message("   ...provided erosivity data validated") }
    }

    # Extract erosivity values from rasters
    erosivity.values <- tryCatch(
      expr = {
        fieldcoveR::get.parcel.erosivity(
          r.erosivity      = r.erosivity.data,
          v.parcel         = v.parcel,
          year             = year.focus,
          resolution       = resolution.erosivity,
          raster.digits    = digits.erosivity,
          skip.crs         = TRUE,
          verbose          = verbose.inner,
          ...
        )
      },
      error = function(e) {
        stop("Failed to extract erosivity values. Error: ", conditionMessage(e))
      }
    )

    if (verbose.detailed) {
      message("   ...erosivity values extracted (n = ", length(erosivity.values), ")")
    }
  }


  # ===========================================================================
  # SECTION 6: STEP 4 - C-FACTOR COMPUTATION
  # ===========================================================================

  if (verbose) {
    message("\n[STEP 4] Computing C-factor")
  }

  # Prepare crop SLR matching values
  SLR.values <- c(target.info, SLR.values)[col.SLR]

  # Prepare reference C-factor
  crop.Cfac.value <- c(target.info, col.ref.Cfactor)[col.ref.Cfactor]

  # year.focus <- if (period.focus == "preparation") { year } else { year }

  # Compute C-factor
  crop.Cfactor <- tryCatch(
    expr = {
      fieldcoveR::compute.crop.Cfactor(
        year                 = year,
        # Phenology
        ref.pheno.data       = ref.pheno.data,
        col.ref.pheno        = col.ref.pheno,
        pheno.values         = pheno.values,
        # Phenological adaptation
        # Rescaling the calendar needs BOTH observed dates: if either could not
        # be retrieved (no phenology raster, or a NaN/Na raster value), fall
        # back to the crop's reference dates rather than adapting on one end.
        new.stage.start.date = if (length(new.pheno.dates) >= 2) { new.pheno.dates[[1]] } else { NULL },
        new.stage.end.date   = if (length(new.pheno.dates) >= 2) { new.pheno.dates[[2]] } else { NULL },
        stage.start          = stage.start,
        stage.end            = stage.end,
        period.focus         = period.focus,
        pheno.date.format    = pheno.date.format,
        # Reference annual C factor
        ref.Cfactor          = ref.Cfactor,
        col.ref.Cfactor      = col.ref.Cfactor,
        crop.Cfac.value      = crop.Cfac.value,
        col.ref.Cfactor.val  = col.ref.Cfactor.val,
        # Soil loss ratio
        ref.SLR.data         = ref.SLR.data,
        SLR.cols             = col.SLR,
        SLR.values           = SLR.values,
        # Erosivity
        erosivity.values     = erosivity.values,
        resolution           = resolution,
        # other arguments
        management           = management,
        aggregate.FUN        = mean,
        na.rp                = na.rp,
        round.digits         = round.digits,
        all.stages           = all.stages,
        crop.stages          = crop.stages,
        cover.stages         = cover.stages,
        prep.stages          = prep.stages,
        pheno.skip.format    = pheno.skip.format,
        final.stage.duration = final.stage.duration,
        digits.rel.dur       = digits.rel.dur,
        digits.Cfac          = digits.Cfac,
        is.cover.crop        = is.cover.crop,
        return.format        = "compiled",
        verbose              = verbose.inner
      )
    },
    error = function(e) {
      stop("Failed to compute in 'compute.crop.Cfactor'. Error: ", conditionMessage(e))
    }
  )

  if (verbose.detailed) {
    message("   ...C-factor computation completed")
  }

  # ===========================================================================
  # SECTION 7: RESULT ASSEMBLY and OUTPUT
  # ===========================================================================

  if (verbose) {
    message("\n[COMPLETE] C-factor computation finished successfully")
  }

  if (verbose.detailed) {
    message("  Field: '", field.id, "' | Crop: '", target.crop[2],
            "' | Year: ", year, " (focused to ", year.focus, ") | Resolution: ",
            resolution)
  }

  # Assign names to crop identifiers for output
  names(target.crop) <- col.dictionary

  # Assemble final output vector
  to.return <- c(
    "field.id"      = field.id,
    "year"          = year,
    "year.focus"    = year.focus,
    "period.focus"  = period.focus,
    "resolution"    = resolution,
    target.crop,
    crop.Cfactor
  )
  to.return <- unlist(to.return)


  # Attach metadata
  attr(to.return, "error.log") <- if (length(error.log) == 0) NULL else error.log

  if (verbose.detailed && !is.null(error.log)) {
    message("\n [WARNINGS] Errors logged during execution:")
    for (msg in error.log) {
      message("  -", msg)
    }
  }

  return(to.return)
}
