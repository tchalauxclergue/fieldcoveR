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
#' \code{dictionary}; (2) retrieval of reference phenological stage dates,
#' optionally refined using observed phenology rasters (e.g., JKI PHASE data),
#' with automatic year-shift handling for crops overwintering across the
#' calendar boundary; (3) extraction and aggregation of erosivity values from
#' raster time series matching the parcel and temporal resolution; (4) final
#' C-factor computation via \code{\link[CoveR]{compute.Cfactor}}.
#' See the package vignette \code{vignette("Cfactor-workflow", package = "CoveR")}
#' for a detailed description of each step.
#'
#' @param year Numeric. Calendar year for which the C-factor is computed.
#' @param field.id Character. Unique parcel identifier (single string).
#' @param v.parcel A spatial object (\code{SpatVector}, \code{sf}, or
#'   \code{SpatialPolygonsDataFrame}) representing the target parcel geometry.
#' @param target.crop Vector identifying the crop to search for in
#'   \code{dictionary} (matched against \code{dictionary.columns}).
#' @param resolution Character string, one of \code{"day"}, \code{"week"},
#'   \code{"2-week"}, \code{"month"}, \code{"2-month"}, \code{"3-month"},
#'   \code{"4-month"}, \code{"6-month"}, or \code{"year"}. Temporal resolution
#'   at which the C-factor is aggregated. Matched via \code{match.arg()}.
#' @param dictionary Data frame used to identify \code{target.crop}.
#' @param dictionary.columns Character vector of column names in
#'   \code{dictionary} used for crop matching.
#' @param ref.pheno.data Data frame of reference phenological stage dates
#'   (e.g., Auerswald et al. 2021 STR dataset).
#' @param pheno.columns Character vector of column names in
#'   \code{ref.pheno.data} used for crop matching.
#' @param pheno.date.format Character. Date format used in phenological data
#'   (default \code{"\%d-\%b"}).
#' @param ref.new.pheno.data Optional data frame linking crops to observed
#'   phenology raster labels (e.g., JKI crop codes). If \code{NULL}, no
#'   phenology refinement is attempted.
#' @param new.pheno.columns Optional character vector of matching columns in
#'   \code{ref.new.pheno.data}.
#' @param path.to.new.pheno Optional path to the directory containing observed
#'   phenology raster files.
#' @param new.pheno.file.format Character. File extension of phenology rasters
#'   (default \code{".tif"}).
#' @param new.pheno.labelling Character. Column name in
#'   \code{ref.new.pheno.data} identifying the crop label used in raster file
#'   names.
#' @param new.pheno.stage.codes Named numeric vector with elements
#'   \code{"start"} and \code{"end"}, giving the phenological stage codes used
#'   to identify start/end rasters (e.g. \code{c(start = 10, end = 24)}).
#' @param stage.start,stage.end Character. Names of the reference phenological
#'   stages (in \code{ref.pheno.data}) corresponding to crop start and end
#'   (default \code{"SB"} and \code{"H"}).
#' @param period.focus Character, \code{"start"} or \code{"end"}. Determines
#'   which stage is used as anchor when handling year-shift for overwintering
#'   crops.
#' @param all.stages,crop.stages,prep.stages Character vectors listing all
#'   phenological stage codes, those under crop cover, and those under soil
#'   preparation, respectively.
#' @param path.erosivity.data Path to the directory containing erosivity
#'   raster files.
#' @param erosivity.file.format Character. File extension of erosivity rasters
#'   (default \code{".tif"}).
#' @param erosivity.resolution Optional character string specifying the
#'   temporal resolution of erosivity data. Defaults to \code{resolution} if
#'   \code{NULL}.
#' @param erosivity.pattern Optional character vector of date patterns used to
#'   search erosivity files. Auto-generated if \code{NULL}.
#' @param erosivity.sep Character. Separator used in generated erosivity date
#'   patterns (default \code{"_"}).
#' @param ref.SLR.data Data frame of reference Soil Loss Ratio (SLR) values.
#' @param SLR.columns Character vector of column names in \code{ref.SLR.data}
#'   used for crop matching.
#' @param SLR.values Optional named vector of additional SLR matching values
#'   (e.g., cultivation type, previous crop). Merged with phenological data if
#'   \code{NULL}.
#' @param pheno.skip.format Character. Placeholder value indicating a missing
#'   phenological stage date (default \code{"n.r."}).
#' @param na.rp Logical. If \code{TRUE}, replaces missing aggregated values
#'   (default \code{TRUE}).
#' @param round.digits Integer. Rounding precision for SLR aggregation
#'   (default \code{2}).
#' @param stage.end.duration Integer. Duration (in days) assigned to the final
#'   phenological stage (default \code{1L}).
#' @param digits.rel Integer. Rounding precision for erosivity aggregation
#'   (default \code{4}).
#' @param round.Cfac Integer. Rounding precision for the C-factor
#'   (default \code{2}).
#' @param save.dir Optional path to a directory used for caching reprojected
#'   rasters (phenology and erosivity).
#' @param verbose Logical. If \code{TRUE}, prints step-level progress messages
#'   (default \code{TRUE}).
#' @param verbose.detailed Logical. If \code{TRUE}, prints detailed
#'   intermediate messages within each step (default \code{FALSE}).
#' @param verbose.inner Logical. If \code{TRUE}, passes verbose output down to
#'   internal \code{CoveR} functions (default \code{FALSE}).
#' @param extensive.results Logical. If \code{TRUE}, returns the full list of
#'   intermediate results (phenology, SLR, erosivity, C-factor by resolution)
#'   in addition to the summary vector; if \code{FALSE}, returns only the
#'   summary vector (default \code{TRUE}).
#'
#' @return
#' If \code{extensive.results = FALSE}, a named vector combining parcel ID,
#' crop identification, year, resolution, phenological stage dates, erosivity
#' values, SLR values, and C-factor values (by resolution and annual).
#' If \code{extensive.results = TRUE}, a list additionally containing the
#' full intermediate outputs (\code{pheno.data.crop}, \code{stage.calendar},
#' \code{SLR.calendar}, \code{SLR.resolution}, \code{REI.resolution},
#' \code{Cfactor.resolution}, \code{Cfactor.annual}) alongside the erosivity
#' values.
#'
#' @seealso \code{\link[CoveR]{compute.Cfactor}},
#'   \code{\link[CoveR]{crop.finder}},
#'   \code{\link[CoveR]{get.parcel.erosivity}},
#'   \code{\link[CoveR]{get.or.cache.raster}}
#'
#' @examples
#' \dontrun{
#' result <- compute.field.crop.Cfactor(
#'   year                  = 2022,
#'   field.id                   = "DEBYLI8648000009",
#'   v.parcel              = v.parcel,
#'   target.crop           = c(115, "Winter wheat (soft wheat)"),
#'   resolution            = "month",
#'   dictionary            = dictionary.test,
#'   dictionary.columns    = c("Nutzung_code", "Nutzung_besch"),
#'   ref.pheno.data        = ref.pheno.data,
#'   pheno.columns         = c("Group", "Category", "Crop"),
#'   ref.new.pheno.data    = ref.new.pheno.data,
#'   new.pheno.columns     = c("Group", "Category", "Crop"),
#'   path.to.new.pheno     = path.to.new.pheno,
#'   new.pheno.labelling   = c("Code"),
#'   all.stages            = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
#'   crop.stages           = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
#'   prep.stages           = c("F"),
#'   path.erosivity.data   = path.erosivity.data,
#'   ref.SLR.data          = ref.SLR.data,
#'   SLR.columns           = c("Group", "Cultivation_type", "Previous_crop"),
#'   SLR.values            = c("Cultivation_type" = "conventional",
#'                              "Previous_crop" = ""),
#'   save.dir              = "path/to/cache",
#'   verbose               = TRUE,
#'   verbose.detailed      = TRUE,
#'   extensive.results     = TRUE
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
  resolution            = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
  dictionary,
  dictionary.columns,
  ref.pheno.data,
  pheno.columns,
  pheno.date.format     = "%d-%b",
  ref.new.pheno.data    = NULL,
  new.pheno.columns     = NULL,
  path.to.new.pheno     = NULL,
  new.pheno.file.format = ".tif",
  new.pheno.labelling   = NULL,
  new.pheno.stage.codes = NULL,
  stage.start           = "SB",
  stage.end             = "H",
  period.focus          = "end",
  all.stages,
  crop.stages,
  prep.stages,
  path.erosivity.data,
  erosivity.file.format = ".tif",
  erosivity.resolution  = NULL,
  erosivity.pattern     = NULL,
  erosivity.sep         = "_",
  ref.SLR.data,
  SLR.columns,
  SLR.values            = NULL,
  pheno.skip.format     = "n.r.",
  na.rp                 = TRUE,
  round.digits          = 2,
  stage.end.duration    = 1L,
  digits.rel            = 4,
  round.Cfac            = 2,
  save.dir              = NULL,
  verbose               = TRUE,
  verbose.detailed      = FALSE,
  verbose.inner         = FALSE,
  extensive.results     = TRUE,
  clip.method           = "mask",
  clip.snap             = "in",
  clip.touches          = TRUE,
  raster.FUN            = mean
) {


  # Validation

  resolution <- match.arg(resolution)

  if (!is.numeric(year)) {
    stop("'year' must be a numeric value")
  }

  if (!is.character(field.id) || length(field.id) != 1) {
    stop("'field.id' must be a single character string")
  }

  if (!inherits(v.parcel, c("SpatVector", "sf", "SpatialPolygonsDataFrame"))) {
    stop("'v.parcel' must be a spatial object (SpatVector, sf or SpatialPolygonsDataFrame)")
  }

  if (missing(target.crop)) {
    stop("'target.crop' must be filled")
  }

  if (!is.data.frame(dictionary)) {
    stop("'dictionary' must be a data.frame")
  }

  if (!all(dictionary.columns %in% colnames(dictionary))) {
    stop("'dictionary.columns' contains invalid column names")
  }

  if (is.null(ref.pheno.data) || !is.data.frame(ref.pheno.data)) {
    stop("'ref.pheno.data' must be provided as a data.frame")
  }

  if (is.null(ref.SLR.data) || !is.data.frame(ref.SLR.data)) {
    stop("'ref.SLR.data' must be provided as a data.frame")
  }

  if (is.null(all.stages) || is.null(crop.stages) || is.null(prep.stages)) {
    stop("'all.stages', 'crop.stages', and 'prep.stages' must be provided")
  }

  if (!dir.exists(path.to.new.pheno) && !is.null(path.to.new.pheno)) {
    stop("'path.to.new.pheno' directory does not exist: ", path.to.new.pheno)
  }

  if (!dir.exists(path.erosivity.data)) {
    stop("'path.erosivity.data' directory does not exist: ", path.erosivity.data)
  }

  year.focus <- year


  # ----- Step 1: Get crop phenological information -----

  if (verbose) {
    message("\n[STEP 1] Looking for crop in dictionary")
  }

  target.info <- tryCatch(
    expr = {
      CoveR::crop.finder(
        data = dictionary,
        columns = dictionary.columns,
        values = target.crop
      ) |> unlist()
    },
    error = function(e) {
      stop("Crop '", paste(target.crop, collapse = " - "),
           "' not found in dictionary. Error: ", conditionMessage(e))
    }
  )

  if (verbose.detailed) {
    message("   ...crop found in dictionary")
  }


  # ----- Step 2: Get phenological information -----

  if (verbose) {
    message("\n[STEP 2] Looking for crop phenological information")
  }

  # 2.a: Get reference phenological dates
  pheno.data.target <- tryCatch(
    expr = {
      CoveR::crop.finder(
        data    = ref.pheno.data,
        columns = pheno.columns,
        values  = target.info[pheno.columns]
      ) |> unlist()
    },
    error = function(e) {
      stop("Crop information not found in 'ref.pheno.data'. Error: ",
           conditionMessage(e))
    }
  )

  # Prepare crop pheno values
  pheno.values <- pheno.data.target[pheno.columns]

  # Prepare crop SLR values
  crop.SLR.values <- c(target.info, SLR.values)[SLR.columns]



  if (verbose.detailed) {
    message("   ...phenological data retrieved for: ",
            paste(pheno.values, collapse = " / "))
  }

  new.pheno.dates <- NULL


  # Get the parcel CRS information
  ref.info      <- terra::crs(v.parcel, describe = TRUE)
  ref.epsg.code <- paste0(ref.info$authority, ref.info$code)



  # 2.b: Adapt stages with observation (optional)
  if (!is.null(ref.new.pheno.data) && !is.null(new.pheno.columns)) {

    if (verbose) {
      message("\n[STEP 2B] Adapting phenological stages with observed data")
    }

    new.pheno.data.target <- tryCatch(
      expr = {
        CoveR::crop.finder(
          data = ref.new.pheno.data,
          columns = new.pheno.columns,
          values = target.info[new.pheno.columns],
          ignore.no.match = TRUE
        ) |> unlist()
      },
      error = function(e) {
        if (verbose.detailed) {
          message("   <!> No match in 'ref.new.pheno.data'. Skipping adaptation.")
        }
        return(NULL)
      }
    )

    if (!is.null(new.pheno.data.target)) {

      new.pheno.label <- new.pheno.data.target[new.pheno.labelling]

      if (verbose.detailed) {
        message("   ...searching for 'start' (",new.pheno.stage.codes["start"],
                ") and 'end' (", new.pheno.stage.codes["end"], ") stage files...")
      }

      new.pheno.dates <- list()

      for (stage.name in names(new.pheno.stage.codes)) {

        if (verbose.detailed) {
          message("   ...processing '", stage.name, "' stage...")
        }

        r.pheno <- tryCatch(
          expr = {
            CoveR::get.or.cache.raster(
              patterns = c(new.pheno.label,
                           new.pheno.stage.codes[[stage.name]],
                           year),
              path.to.raw = path.to.new.pheno,
              file.format = new.pheno.file.format,
              ref = v.parcel,
              save.dir = save.dir,
              cache.subdir = "CoveR/Phenology",
              label = stage.name,
              verbose = verbose,
              verbose.detailed = verbose.inner
            )
          },
          error = function(e) {
            stop("Failed to retrieve phenology raster for '", stage.name,
                 "' stage. Error: ", conditionMessage(e))
          }
        )

        new.pheno.dates[[stage.name]] <- tryCatch(
          expr = {
            CoveR::get.parcel.pheno.date(
              r.pheno        = r.pheno,
              v.parcel       = v.parcel,
              year           = year,
              date.to.format = pheno.date.format,
              skip.crs       = TRUE,
              clip.method    = clip.method,
              clip.snap      = clip.snap,
              clip.touches   = clip.touches,
              verbose        = verbose.inner
            )$calendar.date
          },
          error = function(e) {
            stop("Failed to extract phenological date for '", stage.name,
                 "' stage. Error: ", conditionMessage(e))
          }
        )

        if (verbose.detailed) {
          message("   ...date extracted: ", new.pheno.dates[[stage.name]])
        }
      }

      if (verbose) {
        message("   ...new phenological dates extracted: '",
                paste(new.pheno.dates, collapse = "' and '"), "'")
      }

      if (!is.null(new.pheno.dates)) {
        if (period.focus == "start") {

          new.pheno.dates.corr <- as.Date(
            sprintf("%s-%d", new.pheno.dates, year),
            format = paste(pheno.date.format, "%Y", sep = "-")
          )

          if (new.pheno.dates.corr[[1]] > new.pheno.dates.corr[[2]]) {
            year.focus <- year - 1L
          }

        }
      }
    }
  }



  # ----- Step 3: Get erosivity -----

  if (verbose) {
    message("\n[STEP 3] Extracting erosivity information")
  }

  # Determine erosivity temporal resolution
  if (is.null(erosivity.resolution)) {
    erosivity.resolution <- resolution
    if (verbose.detailed) {
      message("   <!> No 'erosivity.resolution' provided. Using 'resolution' = '",
              resolution, "'.")
    }
  }

  # Generate erosivity resolution
  if (is.null(erosivity.pattern)) {

    if (verbose.detailed) {
      message("   ...generating date patterns for resolution '",
              erosivity.resolution, "'...")
    }

    erosivity.pattern <- tryCatch(
      expr = {
        generate.date.patterns(
          year = year.focus,
          resolution = erosivity.resolution,
          verbose = verbose.detailed
        )
      },
      error = function(e) {
        stop("Failed to generate erosivity date patterns. Error: ",
             conditionMessage(e))
      }
    )
  }

  if (verbose.detailed) {
    message("   ...found ", length(unlist(erosivity.pattern)),
            " expected date patterns")
  }


  # Get erosivity information
  if (verbose.detailed) {
    message("   ...looking for erosivity files...")
  }

  r.ero <- list()

  for (d in unlist(erosivity.pattern)) {

    r.ero[[d]] <- tryCatch(
      expr = {
        CoveR::get.or.cache.raster(
          patterns = d,
          path.to.raw = path.erosivity.data,
          file.format = erosivity.file.format,
          ref = v.parcel,
          save.dir = save.dir,
          cache.subdir = "CoveR/Erosivity",
          verbose = verbose,
          verbose.detailed = verbose.inner
        )
      },
      error = function(e) {
        warning("Could not retrieve erosivity file for pattern '", d,
                "'. Error: ", conditionMessage(e))
        return(NULL)
      }
    )
  }

  if (verbose.detailed) {
    message("   ...erosivity files collected...")
  }

  # Calculate erosivity
  val.ero <- tryCatch(
    expr = {
      CoveR::get.parcel.erosivity(
        r.erosivity = r.ero,
        v.parcel = v.parcel,
        year = year.focus,
        resolution = erosivity.resolution,
        clip.method = clip.method,
        clip.snap = clip.snap,
        clip.touches = clip.touches,
        raster.FUN = mean,
        raster.digits = 0,
        skip.crs = TRUE,
        verbose = verbose.inner
      )
    },
    error = function(e) {
      stop("Failed to extract erosivity values. Error: ", conditionMessage(e))
    }
  )

  if (verbose.detailed) {
    message("   ...erosivity values extracted")
  }


  # ----- Step 4 calculating C factor -----

  if (verbose) {
    message("\n[STEP 4] Computing C factor")
  }

  crop.Cfactor <- tryCatch(
    expr = {
      CoveR::compute.Cfactor(
        ref.pheno.data       = ref.pheno.data,
        pheno.columns        = pheno.columns,
        pheno.values         = pheno.values,
        new.stage.start.date = new.pheno.dates$start,
        new.stage.end.date   = new.pheno.dates$end,
        stage.start          = stage.start,
        stage.end            = stage.end,
        year                 = year,
        period.focus         = period.focus,
        pheno.date.format    = pheno.date.format,
        ref.SLR.data         = ref.SLR.data,
        SLR.columns          = SLR.columns,
        SLR.values           = crop.SLR.values,
        dt.erosivity         = val.ero,
        resolution           = resolution,
        aggregate.FUN        = mean,
        na.rp                = na.rp,
        round.digits         = round.digits,
        all.stages           = all.stages,
        crop.stages          = crop.stages,
        prep.stages          = prep.stages,
        pheno.skip.format    = pheno.skip.format,
        stage.end.duration   = stage.end.duration,
        digits.rel           = digits.rel,
        round.Cfac           = round.Cfac,
        verbose              = verbose,
        extensive.results    = TRUE
      )
    },
    error = function(e) {
      stop("Failed to compute C factor. Error: ", conditionMessage(e))
    }
  )

  if (verbose.detailed) {
    message("   ...C factor computation completed")
  }


  # ----- Result output -----

  if (verbose) {
    message("\n[COMPLETE] C factor computation finished successfully for: ",
            "parcel '", field.id, "' | crop '", target.crop[2], "' | year ", year)
  }


  # To return
  names(target.crop) <- dictionary.columns
  names(crop.Cfactor$SLR.resolution) <- paste0("SLR_", names(crop.Cfactor$SLR.resolution))
  names(crop.Cfactor$REI.resolution) <- paste0("REI_", names(crop.Cfactor$REI.resolution))
  names(crop.Cfactor$Cfactor.resolution) <- paste0("Cfac.", resolution, "_", names(crop.Cfactor$Cfactor.resolution))
  names(crop.Cfactor$Cfactor.annual) <- paste0("Cfac.annual_", year)
  names(val.ero) <- paste0("Erosivity_", names(val.ero))

  to.return <- c(
    "Field.ID" = field.id,
    target.crop,
    "Year" = year,
    "Period.focus" = period.focus,
    "Focus.year" = crop.Cfactor$stage.calendar$year,
    "Resolution" = resolution,
    crop.Cfactor$pheno.data.crop,
    crop.Cfactor$pheno.stage.dates,
    crop.Cfactor$SLR.resolution,
    val.ero,
    crop.Cfactor$REI.resolution,
    crop.Cfactor$Cfactor.resolution,
    crop.Cfactor$Cfactor.annual
  ) |> unlist()

  if (extensive.results) {
    crop.Cfactor$pheno.data.crop <- to.return
    to.return <- c(
      crop.Cfactor,
      val.ero
      )
  }

  return(to.return)
}
