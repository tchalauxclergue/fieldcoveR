#' Compute the Cover-Management Factor (C-factor) for a Crop on a Specific Field and Year
#'
#' @description
#' Computes the RUSLE C-factor (Cover-Management Factor) for a single crop
#' grown on a specific parcel during a given year. Orchestrates crop
#' identification, phenological stage retrieval (with optional refinement
#' using remote-sensing-derived phenology), erosivity extraction from raster
#' time series, and final C-factor computation at both the specified temporal
#' resolution and annual scale.
#'
#' @details
#' The function proceeds through four steps: (1) crop identification in
#' \code{df.dictionary}; (2) retrieval of reference phenological stage dates,
#' optionally refined using observed phenology rasters (e.g., JKI PHASE data),
#' with automatic year-shift handling for crops overwintering across the
#' calendar boundary; (3) extraction and aggregation of erosivity values from
#' raster time series matching the parcel and temporal resolution; (4) final
#' C-factor computation via \code{\link[CoveR]{compute.crop.Cfactor}}.
#'
#' **Phenological adaptation:** When new phenology data is provided (via
#' \code{r.new.pheno} or \code{path.to.new.pheno}), the function refines
#' reference phenological stage dates with observed data. For overwintering
#' crops with \code{period.focus = "preparation"}, the previous calendar year is
#' automatically used to capture the full crop cycle.
#'
#' See the package vignette \code{vignette("Cfactor-workflow", package = "CoveR")}
#' for a detailed description of each step.
#'
#' @param year Numeric. Calendar year (integer) for which the C-factor is
#'   computed. Must be within the range [1900, 2100].
#' @param field.id Character. Unique parcel identifier (single string).
#' @param v.parcel A spatial object (\code{SpatVector}, \code{sf}, or
#'   \code{SpatialPolygonsDataFrame}) representing the target parcel geometry.
#'   Must contain exactly one feature.
#' @param target.crop Vector identifying the crop to search for in
#'   \code{df.dictionary} (matched against \code{col.dictionary}). Can be
#'   numeric (code), character (description), or mixed. Must not be empty.
#' @param is.cover.crop Logical. If \code{TRUE}, treats the crop as a cover
#'   crop and applies cover-crop-specific stage logic (default \code{FALSE}).
#' @param resolution Character string, one of \code{"day"}, \code{"week"},
#'   \code{"2-week"}, \code{"month"}, \code{"2-month"}, \code{"3-month"},
#'   \code{"4-month"}, \code{"6-month"}, or \code{"year"}. Temporal resolution
#'   at which the C-factor is aggregated. Matched via \code{match.arg()}.
#' @param df.dictionary Data frame used to identify \code{target.crop}.
#' @param col.dictionary Character vector of column names in
#'   \code{df.dictionary} used for crop matching.
#' @param col.dictionary.is.cov Character. Column name in \code{df.dictionary}
#'   indicating cover crop status (default \code{"is_cover_crop"}).
#' @param col.dictionary.is.ovwint Character. Column name in \code{df.dictionary}
#'   indicating overwintering status (default \code{"Overwintering"}).
#' @param ref.pheno.data Data frame of reference phenological stage dates
#'   (e.g., Auerswald et al. 2021 STR dataset). Required unless crop is a
#'   cover crop.
#' @param col.ref.pheno Character vector of column names in
#'   \code{ref.pheno.data} used for crop matching.
#' @param pheno.date.format Character. Date format used in phenological data
#'   (default \code{"\%d-\%b"}, e.g., "15-May").
#' @param ref.new.pheno.data Optional data frame linking crops to observed
#'   phenology raster labels (e.g., JKI crop codes). Required if
#'   \code{path.to.new.pheno} is provided.
#' @param col.new.pheno Optional character vector of matching columns in
#'   \code{ref.new.pheno.data}. Required if \code{ref.new.pheno.data} is
#'   provided.
#' @param path.to.new.pheno Optional path to directory containing observed
#'   phenology raster files. Ignored if \code{r.new.pheno} is provided.
#' @param r.new.pheno Optional named list of SpatRaster objects with elements
#'   \code{"preparation"} and \code{"harvest"} containing pre-loaded phenology rasters.
#'   If provided, \code{path.to.new.pheno} is ignored.
#' @param r.file.format Character. File extension of phenology rasters
#'   (default \code{".tif"}).
#' @param col.new.pheno.code Character. Column name in \code{ref.new.pheno.data}
#'   identifying the crop label used in raster file names.
#' @param new.pheno.stage.codes Named numeric vector with elements \code{"preparation"}
#'   and \code{"harvest"}, giving the phenological stage codes used to identify
#'   start/end rasters (e.g., \code{c(start = 10, end = 24)}).
#' @param new.pheno.stage.pattern Optional named character vector with elements
#'   \code{"preparation"} and \code{"harvest"} containing custom file name patterns for
#'   phenology rasters. If \code{NULL} (default), patterns are auto-generated
#'   from \code{new.pheno.stage.codes} and crop label.
#' @param stage.start Character. Name of the reference phenological stage
#'   in \code{ref.pheno.data} corresponding to crop start (default \code{"SB"}).
#' @param stage.end Character. Name of the reference phenological stage
#'   in \code{ref.pheno.data} corresponding to crop end (default \code{"H"}).
#' @param period.focus Character, one of \code{"preparation"} or \code{"harvest"}.
#'   Determines which phenological stage is used as anchor when handling
#'   year-shift for overwintering crops. If \code{"preparation"} and crop is
#'   overwintering, the previous calendar year is used (default \code{"harvest"}).
#' @param all.stages Character vector listing all phenological stage codes
#'   recognized in the workflow (default includes F, SB, P10PrC, P50PrC, P75PrC, H).
#' @param crop.stages Character vector listing phenological stage codes
#'   corresponding to active crop growth (typically excludes soil preparation).
#' @param cover.stages Character vector listing phenological stage codes
#'   for cover crop growth (subset of \code{all.stages}).
#' @param prep.stages Character vector listing phenological stage codes
#'   corresponding to soil preparation (default \code{c("F")}).
#' @param final.stage.duration Integer. Duration (in days) assigned to the final
#'   phenological stage (default \code{1L}).
#' @param path.erosivity.data Path to directory containing erosivity raster files.
#'   Required unless \code{r.erosivity.data} is provided.
#' @param r.erosivity.data Optional named list of SpatRaster objects containing
#'   pre-loaded erosivity rasters. Names must match generated erosivity patterns.
#'   If provided, \code{path.erosivity.data} is ignored.
#' @param erosivity.file.format Character. File extension of erosivity rasters
#'   (default \code{".tif"}).
#' @param resolution.erosivity Optional character string specifying the
#'   temporal resolution of erosivity data. Defaults to \code{resolution}
#'   if \code{NULL}.
#' @param erosivity.pattern Optional character vector of date patterns used
#'   to search for erosivity files. Auto-generated if \code{NULL} based on
#'   \code{resolution.erosivity} and target year(s).
#' @param erosivity.sep Character. Separator used in generated erosivity date
#'   patterns (default \code{"_"}).
#' @param ref.SLR.data Data frame of reference Soil Loss Ratio (SLR) values.
#' @param col.SLR Character vector of column names in \code{ref.SLR.data}
#'   used for crop and management matching.
#' @param SLR.values Optional named vector of additional SLR matching values
#'   (e.g., cultivation type, previous crop). Names must be a subset of
#'   \code{col.SLR}. If provided, merged with crop information from
#'   \code{df.dictionary}.
#' @param pheno.skip.format Character. Placeholder value indicating a missing
#'   phenological stage date (default \code{"n.r."}).
#' @param na.rp Logical. If \code{TRUE} (default), replaces missing aggregated
#'   values with appropriate defaults.
#' @param round.digits Integer. Rounding precision for SLR aggregation
#'   (default \code{2}).
#' @param final.stage.duration Integer. Duration (in days) assigned to the final
#'   phenological stage (default \code{1L}).
#' @param digits.rel.dur Integer. Rounding precision for erosivity aggregation
#'   (default \code{4}).
#' @param digits.erosivity Integer. Rounding precision for extracted erosivity
#'   values (default \code{0}).
#' @param digits.Cfac Integer. Rounding precision for final C-factor output
#'   (default \code{2}).
#' @param save.dir Optional path to directory used for caching reprojected
#'   rasters (phenology and erosivity). If \code{NULL}, no caching is performed.
#' @param verbose Logical. If \code{TRUE} (default), prints step-level
#'   progress messages.
#' @param verbose.detailed Logical. If \code{TRUE}, prints detailed
#'   intermediate messages within each step (default \code{FALSE}).
#' @param verbose.inner Logical. If \code{TRUE}, passes verbose output to
#'   internal \code{CoveR} functions (default \code{FALSE}).
#'
#' @return
#' A named vector combining parcel ID, crop identification, year, resolution,
#' phenological stage dates, erosivity values, SLR values, and C-factor values
#' (by resolution and annual). Vector names correspond to the parameter/output
#' names. Attributes include:
#' \itemize{
#'   \item \code{call.time}: Elapsed computation time (in seconds).
#'   \item \code{error.log}: Warnings or non-critical errors encountered.
#' }
#'
#' @seealso \code{\link[CoveR]{compute.crop.Cfactor}},
#'   \code{\link[CoveR]{crop.finder}},
#'   \code{\link[CoveR]{get.parcel.erosivity}},
#'   \code{\link[CoveR]{get.or.cache.raster}},
#'   \code{\link[CoveR]{get.parcel.pheno.date}}
#'
#' @examples
#' \dontrun{
#' result <- compute.field.crop.Cfactor(
#'   year                  = 2022,
#'   field.id              = "DEBYLI8648000009",
#'   v.parcel              = v.parcel,
#'   target.crop           = c(115, "Winter wheat (soft wheat)"),
#'   resolution            = "month",
#'   df.dictionary            = df.dictionary.test,
#'   col.dictionary    = c("Nutzung_code", "Nutzung_besch"),
#'   ref.pheno.data        = ref.pheno.data,
#'   col.ref.pheno         = c("Group", "Category", "Crop"),
#'   ref.new.pheno.data    = ref.new.pheno.data,
#'   col.new.pheno     = c("Group", "Category", "Crop"),
#'   path.to.new.pheno     = path.to.new.pheno,
#'   col.new.pheno.code   = "Code",
#'   new.pheno.stage.codes = c(start = 10, end = 24),
#'   all.stages            = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
#'   crop.stages           = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
#'   prep.stages           = c("F"),
#'   path.erosivity.data   = path.erosivity.data,
#'   ref.SLR.data          = ref.SLR.data,
#'   col.SLR           = c("Group", "Cultivation_type", "Previous_crop"),
#'   SLR.values            = c("Cultivation_type" = "conventional",
#'                              "Previous_crop" = ""),
#'   save.dir              = "path/to/cache",
#'   verbose               = TRUE,
#'   verbose.detailed      = TRUE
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
    is.cover.crop            = FALSE,
    period.focus             = c("harvest", "preparation"),
    resolution               = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    # dictionary
    df.dictionary,
    col.dictionary,
    col.dictionary.is.cov    = "is_cover_crop",
    col.dictionary.is.ovwint = "Overwintering",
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
    col.new.pheno.code,
    # Erosivity
    path.erosivity.data      = NULL,
    r.erosivity.data         = NULL,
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
    final.stage.duration       = 1L,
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

  # ═══════════════════════════════════════════════════════════════════════════
  # SECTION 1: INPUT VALIDATION
  # ═══════════════════════════════════════════════════════════════════════════

  error.log <- character()

  has.new.ref.pheno.data <- !is.null(r.new.pheno) || !is.null(path.to.new.pheno)
  # Validate resolution
  resolution <- match.arg(resolution)
  # Validate period.focus
  period.focus <- match.arg(period.focus)

  # ═══════════════════════════════════════════════════════════════════════════
  # SECTION 2: STEP 1 - REFERENCE CROP INFORMATION
  # ═══════════════════════════════════════════════════════════════════════════

  if (verbose) {
    message("\n[STEP 1] Looking for crop in df.dictionary")
  }

  target.info <- tryCatch(
    expr = {
      CoveR::crop.finder(
        data    = df.dictionary,
        columns = col.dictionary,
        values  = target.crop
      )
    },
    error = function(e) {
      stop("Crop '", paste(target.crop, collapse = " - "), "' not found in df.dictionary. ",
           "Error: ", conditionMessage(e))
    }
  )
  target.info <- unlist(target.info)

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
    message("   ...crop found: ", paste(target.info[col.dictionary], collapse = " | "),
            " | Cover crop: ", is.cover.crop, " | Overwintering: ", is.overwintering)
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # SECTION 3: STEP 2 - PHENOLOGICAL INFORMATION
  # ═══════════════════════════════════════════════════════════════════════════

  if (verbose) {
    message("\n[STEP 2] Looking for crop phenological information")
  }

  # Prevent error for cover crops missing in 'ref.pheno.data'
  ignore.no.match <- if (is.cover.crop) {TRUE} else {FALSE}

  pheno.data.target <- tryCatch(
    expr = {
      CoveR::crop.finder(
        data            = ref.pheno.data,
        columns         = col.ref.pheno,
        values          = target.info[col.ref.pheno],
        ignore.no.match = ignore.no.match
      )
    },
    error = function(e) {
      if (is.cover.crop) {
        if (verbose.detailed) {
          message("   <!> Cover crop: no phenological data retrieved (as expected)")
        }
        return(NULL)
      } else {
        stop("Phenological data not found for non-cover crop. Error: ", conditionMessage(e))
      }
    }
  )
  pheno.data.target <- unlist(pheno.data.target)

  # Extract phenological values with robust handling
  if (!is.null(pheno.data.target)) {
    pheno.data.target <- pheno.data.target[c(col.ref.pheno, all.stages)]
    pheno.values <- pheno.data.target[col.ref.pheno]
    if (verbose.detailed) {
      message("   ...phenological data retrieved for: ", paste(pheno.values, collapse = " / "))
    }
  } else {
    # Cover crop with no phenological data
    pheno.values <- rep("", times = length(col.ref.pheno))
    if (verbose.detailed) {
      message("   ...no phenological data (cover crop)")
    }
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # SECTION 4: STEP 2B - ADAPT PHENOLOGY WITH OBSERVED DATA (OPTIONAL)
  # ═══════════════════════════════════════════════════════════════════════════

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

    if (verbose) {
      message("\n[STEP 2B] Adapting phenological stages with observed data")
    }

    # Get phenological information from 'ref.new.pheno.data'
    new.pheno.data.target <- tryCatch(
      expr = {
        CoveR::crop.finder(
          data            = ref.new.pheno.data,
          columns         = col.new.pheno,
          values          = target.info[col.new.pheno],
          ignore.no.match = TRUE
        )
      },
      error = function(e) {
        if (verbose.detailed) {
          message("   <!> No match in 'ref.new.pheno.data': ", conditionMessage(e))
        }
        return(NULL)
      }
    )
    new.pheno.data.target <- unlist(new.pheno.data.target)

    # If phenological information was retrieved
    if (!is.null(new.pheno.data.target)) {

      if (verbose.detailed) {
        message("   ...searching for phenology stages '", names(new.pheno.stage.codes)[[1]], "' (code: ", new.pheno.stage.codes[[1]], ") and '",
                names(new.pheno.stage.codes)[[2]], "' (code: ", new.pheno.stage.codes[[2]], ")...")
      }

      # Extract crop label for raster file matching
      new.pheno.label <- new.pheno.data.target[col.new.pheno.code]

      # Process each phenological stage
      new.pheno.dates <- list()

      for (stage.name in names(new.pheno.stage.codes)) {

        if (verbose.detailed) {
          message("   ...processing '", stage.name, "' stage...")
        }

        # Determine which phenology raster source to use
        if (!is.null(r.new.pheno)) {
          # Use pre-loaded raster
          if (!stage.name %in% names(r.new.pheno)) {
            stop("r.new.pheno is missing element '", stage.name, "'")
          }
          r.pheno <- r.new.pheno[[stage.name]]

        } else if (!is.null(path.to.new.pheno)) {
          # Load from file path
          if (is.null(new.pheno.stage.pattern)) {
            # Auto-generate file pattern
            if (stage.name == "preparation" && is.overwintering) {
              pattern <- c(new.pheno.label, new.pheno.stage.codes[[stage.name]], year - 1L)
            } else {
              pattern <- c(new.pheno.label, new.pheno.stage.codes[[stage.name]], year)
            }
          } else {
            # Use provided pattern
            pattern <- new.pheno.stage.pattern[stage.name]
          }

          r.pheno <- tryCatch(
            expr = {
              CoveR::get.or.cache.raster(
                patterns         = pattern,
                path.to.raw      = path.to.new.pheno,
                file.format      = r.file.format,
                ref              = v.parcel,
                epsg.code        = ref.epsg.code,
                save.dir         = save.dir,
                cache.subdir     = "CoveR/Phenology",
                label            = stage.name,
                verbose          = verbose,
                verbose.detailed = verbose.inner
              )
            },
            error = function(e) {
              stop("Failed to retrieve phenology raster for '", stage.name,
                   "' stage with pattern '", paste(pattern, collapse = "|"),
                   "'. Error: ", conditionMessage(e))
            }
          )

        } else {
          stop("Either 'r.new.pheno' or 'path.to.new.pheno' must be provided")
        }

        # Extract phenological date from raster
        new.pheno.dates[[stage.name]] <- tryCatch(
          expr = {
            CoveR::get.parcel.pheno.date(
              r.pheno        = r.pheno,
              v.parcel       = v.parcel,
              year           = year,
              date.to.format = pheno.date.format,
              skip.crs       = TRUE,
              verbose        = verbose.inner,
              ...
            )$calendar.date
          },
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

      if (verbose.detailed && length(new.pheno.dates) > 0) {
        message("   ...new phenological dates: '",
                names(new.pheno.dates)[[1]], "' = ", new.pheno.dates[[1]], " | '",
                names(new.pheno.dates)[[2]], "' = ", new.pheno.dates[[2]])
      }

    } else {
      if (verbose.detailed) {
        message("   <!> No match in 'ref.new.pheno.data'. Phenological adaptation skipped")
      }
    }
  } else {
    if (verbose.detailed && has.new.ref.pheno.data) {
      message("   <!> New phenology data available but configuration incomplete. Skipping adaptation")
    }
  }

  # ═══════════════════════════════════════════════════════════════════════════
  # SECTION 5: STEP 3 - EROSIVITY EXTRACTION
  # ═══════════════════════════════════════════════════════════════════════════

  if (verbose) {
    message("\n[STEP 3] Extracting erosivity information")
  }

  # Determine target year for erosivity
  year.focus <- year

  if (period.focus == "preparation") {
    year.focus <- year - 1L
    year.focus <- as.integer(year.focus)
    if (verbose.detailed) {
      message("   ...'start' focus: using previous year (", year.focus, ") for erosivity")
    }
  }

  # Determine erosivity temporal resolution
  if (is.null(resolution.erosivity)) {
    resolution.erosivity <- resolution
    if (verbose.detailed) {
      message("   <!> No 'resolution.erosivity' provided. Using 'resolution' = '",
              resolution, "'")
    }
  }

  # Generate erosivity date patterns
  if (is.null(erosivity.pattern)) {

    if (verbose.detailed) {
      message("   ...generating date patterns for erosivity resolution '",
              resolution.erosivity, "'...")
    }

    erosivity.pattern <- tryCatch(
      expr = {
        generate.date.patterns(
          year       = year.focus,
          resolution = resolution.erosivity,
          verbose    = verbose.detailed
        )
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

    # Pre-allocate named list for erosivity rasters
    erosivity.patterns.flat <- unlist(erosivity.pattern)
    r.erosivity.data <- setNames(
      vector("list", length(erosivity.patterns.flat)),
      erosivity.patterns.flat
    )

    # Load each erosivity raster
    for (ep in erosivity.patterns.flat) {

      r.erosivity.data[[ep]] <- tryCatch(
        expr = {
          CoveR::get.or.cache.raster(
            patterns         = ep,
            path.to.raw      = path.erosivity.data,
            file.format      = r.file.format,
            ref              = v.parcel,
            epsg.code        = ref.epsg.code,
            save.dir         = save.dir,
            cache.subdir     = "CoveR/Erosivity",
            label            = ep,
            verbose          = verbose,
            verbose.detailed = verbose.inner
          )
        },
        error = function(e) {
          warning("Could not retrieve erosivity raster for pattern '", ep,
                  "'. Error: ", conditionMessage(e), call. = FALSE)
          return(NULL)
        }
      )
    }

    if (verbose.detailed) {
      message("   ...erosivity rasters loaded")
    }

  } else {

    # Validate provided erosivity data
    if (length(r.erosivity.data) != length(unlist(erosivity.pattern))) {
      stop("Length mismatch: 'r.erosivity.data' has ", length(r.erosivity.data),
           " elements but expected ", length(unlist(erosivity.pattern)),
           " for resolution '", resolution.erosivity, "'")
    }

    expected.names <- unlist(erosivity.pattern)
    missing.names <- setdiff(expected.names, names(r.erosivity.data))
    if (length(missing.names) > 0) {
      stop("'r.erosivity.data' is missing expected names: ",
           paste(missing.names, collapse = ", "))
    }

    if (verbose.detailed) {
      message("   ...provided erosivity data validated")
    }
  }

  # Extract erosivity values from rasters
  erosivity.values <- tryCatch(
    expr = {
      CoveR::get.parcel.erosivity(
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

  # ═══════════════════════════════════════════════════════════════════════════
  # SECTION 6: STEP 4 - C-FACTOR COMPUTATION
  # ═══════════════════════════════════════════════════════════════════════════

  if (verbose) {
    message("\n[STEP 4] Computing C-factor")
  }

  # Prepare crop SLR matching values
  SLR.values <- c(target.info, SLR.values)[col.SLR]

  # Compute C-factor
  crop.Cfactor <- tryCatch(
    expr = {
      CoveR::compute.crop.Cfactor(
        year                 = year,
        ref.pheno.data       = ref.pheno.data,
        col.ref.pheno        = col.ref.pheno,
        pheno.values         = pheno.values,
        new.stage.start.date = new.pheno.dates[[1]],
        new.stage.end.date   = new.pheno.dates[[2]],
        stage.start          = stage.start,
        stage.end            = stage.end,
        period.focus         = period.focus,
        pheno.date.format    = pheno.date.format,
        ref.SLR.data         = ref.SLR.data,
        SLR.cols             = col.SLR,
        SLR.values           = SLR.values,
        erosivity.values     = erosivity.values,
        resolution           = resolution,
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

  # ═══════════════════════════════════════════════════════════════════════════
  # SECTION 7: RESULT ASSEMBLY & OUTPUT
  # ═══════════════════════════════════════════════════════════════════════════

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
    "is.cover.crop" = is.cover.crop,
    target.crop,
    crop.Cfactor
  )
  to.return <- unlist(to.return)

  # Attach metadata
  attr(to.return, "error.log") <- if (length(error.log) == 0) NULL else error.log

  if (verbose.detailed && !is.null(error.log)) {
    message("\n[WARNINGS] Errors logged during execution:")
    for (msg in error.log) {
      message("  •", msg)
    }
  }

  return(to.return)
}
