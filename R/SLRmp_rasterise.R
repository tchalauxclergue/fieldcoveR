#' Rasterize Monthly Soil Loss Ratio (SLR) Proportions
#'
#' This function creates raster maps of monthly SLR proportions by matching
#' cultivation period combinations (start DOY, end DOY, duration) between
#' raster data and tabular SLR monthly proportion data.
#'
#' @param t1.DOY SpatRaster. Raster of start day-of-year (DOY) values for
#'   the cultivation period
#' @param t2.DOY SpatRaster. Raster of end day-of-year (DOY) values for
#'   the cultivation period
#' @param cultivation.dur SpatRaster. Raster of cultivation duration in days.
#'   Must have same extent/resolution as `t1.DOY` and `t2.DOY`
#' @param SLRmp Data frame containing monthly SLR proportions. Typically the
#'   output from `SLR.mp()$SLR.stage`. Must contain columns specified in
#'   `crop.id`, `t1.label`, `t2.label`, `cdur.label`, and `cultiv.period`
#' @param crop.id Character. Column name in `SLRmp` containing crop identifier.
#'   Default: `"Crop.ID"`
#' @param t1.label Character. Column name in `SLRmp` for start DOY.
#'   Default: `"SB_DOY"`
#' @param t2.label Character. Column name in `SLRmp` for end DOY.
#'   Default: `"H_DOY"`
#' @param cdur.label Character. Column name in `SLRmp` for cultivation duration.
#'   Default: `"Duration_days"`
#' @param cultiv.period Character vector of month column names in chronological
#'   order (e.g., `c("Jan_2010", "Feb_2010", ...)`). These must exist in `SLRmp`
#' @param year Integer. Year to include in output filenames. Optional.
#'   Default: `NULL`
#' @param save.each Logical. Should each monthly raster be saved to disk?
#'   Default: `TRUE`
#' @param return.each Logical. Should the list of rasters be returned?
#'   Default: `TRUE`
#' @param datatype Character. Data type for saved rasters (e.g., "FLT4S", "INT2S").
#'   Default: `"FLT4S"`
#' @param gdal.compression Character vector. GDAL compression options.
#'   Default: `c("COMPRESS=LZW", "PREDICTOR=2")`
#' @param collapse.name Logical. Remove spaces from output filenames?
#'   Default: `TRUE`
#' @param save.dir Character. Directory path for saving output rasters.
#'   Required if `save.each = TRUE`. Default: `NULL`
#' @param note Character. Optional note to append to filenames.
#'   Default: `NULL`
#' @param verbose Logical. Print progress messages? Default: `TRUE`
#'
#' @return If `return.each = TRUE`, returns a named list of SpatRaster objects,
#'   one for each month in `cultiv.period`. Names correspond to month labels.
#'   If `return.each = FALSE`, returns `NULL` invisibly.
#'
#' @details
#' The function performs the following steps:
#' \enumerate{
#'   \item Extracts raster values for t1, t2, and duration
#'   \item Creates unique identifier strings ("t1:t2:duration") for each pixel
#'   \item For each month in `cultiv.period`:
#'     \itemize{
#'       \item Matches pixel combinations with SLRmp table rows
#'       \item Assigns corresponding monthly SLR proportion to matched pixels
#'       \item Creates raster from assigned values
#'     }
#'   \item Optionally saves each monthly raster to disk
#'   \item Optionally returns list of all monthly rasters
#' }
#'
#' **Note**: The function uses string matching for efficiency. Ensure that
#' DOY values are consistent between rasters and SLRmp table.
#'
#' @section File Naming:
#' Output files follow this pattern:
#' \code{SLRMonthlyProportion_[crop]_[year]_[month]_[note].tiff}
#'
#' Examples:
#' \itemize{
#'   \item With year and note: \code{SLRMonthlyProportion_202_2011_Jan_CoveR.tiff}
#'   \item Without year: \code{SLRMonthlyProportion_202_Jan_2010_CoveR.tiff}
#'   \item Collapsed: \code{SLRMonthlyProportion_WinterWheat_2011_Jan_2010_CoveR.tiff}
#' }
#'
#' @examples
#' \dontrun{
#' # Load input data
#' t1 <- terra::rast("path/to/start_DOY.tif")
#' t2 <- terra::rast("path/to/end_DOY.tif")
#' duration <- terra::rast("path/to/duration.tif")
#'
#' # Get SLRmp data from SLR.mp() function
#' slr_data <- SLR.mp(PSmp = pheno_data, SLR = slr_table, ...)
#' slr_monthly <- slr_data$SLR.stage
#'
#' # Create monthly SLR rasters
#' monthly_rasters <- SLR.mp.rasterize(
#'   t1.DOY = t1,
#'   t2.DOY = t2,
#'   cultivation.dur = duration,
#'   SLRmp = slr_monthly,
#'   cultiv.period = c("Jan_2010", "Feb_2010", "Mar_2010", "Apr_2010",
#'                     "May_2010", "Jun_2010", "Jul_2010", "Aug_2010",
#'                     "Sep_2010", "Oct_2010", "Nov_2010", "Dec_2010"),
#'   year = 2011,
#'   save.dir = "output/slr_rasters/",
#'   note = "CoveR"
#' )
#'
#' # Access individual months
#' january_slr <- monthly_rasters$Jan_2010
#' terra::plot(january_slr, main = "SLR Proportion - January 2010")
#'
#' # Save without returning (memory efficient for large datasets)
#' SLR.mp.rasterize(
#'   t1.DOY = t1,
#'   t2.DOY = t2,
#'   cultivation.dur = duration,
#'   SLRmp = slr_monthly,
#'   cultiv.period = month_cols,
#'   save.each = TRUE,
#'   return.each = FALSE,  # Don't load all in memory
#'   save.dir = "output/"
#' )
#' }
#'
#' @seealso
#' \code{\link{SLR.mp}} for generating the SLRmp input data
#'
#' @author THomas Chalaux-Clergue
#'
#' @export
SLRmp.rasterise <- function(
    t1.DOY,
    t2.DOY,
    cultivation.dur,
    SLRmp,
    crop.id = "Crop.ID",
    t1.label = "SB_DOY",
    t2.label = "H_DOY",
    cdur.label = "Duration_days",
    cultiv.period,
    year = NULL,
    save.each = TRUE,
    save.dir,
    note,
    collapse.name = TRUE,
    datatype = "FLT4S",
    gdal.compression = c("COMPRESS=LZW", "PREDICTOR=2"),
    return.each = TRUE,
    verbose = TRUE
) {

  # ---- TEP 1: INPUT VALIDATION ----

  require(terra)

  # Validate raster inputs
  if (!inherits(t1.DOY, "SpatRaster")) {
    stop("'t1.DOY' must be a SpatRaster object")
  }
  if (!inherits(t2.DOY, "SpatRaster")) {
    stop("'t2.DOY' must be a SpatRaster object")
  }
  if (!inherits(cultivation.dur, "SpatRaster")) {
    stop("'cultivation.dur' must be a SpatRaster object")
  }

  # Check raster compatibility (extent, resolution, CRS)
  if (!terra::compareGeom(t1.DOY, t2.DOY, stopOnError = FALSE)) {
    stop("'t1.DOY' and 't2.DOY' must have the same extent, resolution, and CRS")
  }
  if (!terra::compareGeom(t1.DOY, cultivation.dur, stopOnError = FALSE)) {
    stop("'cultivation.dur' must have the same extent, resolution, and CRS as t1.DOY")
  }

  # Validate SLRmp dataframe
  if (!is.data.frame(SLRmp)) {
    stop("'SLRmp' must be a data frame")
  }

  required.cols <- c(crop.id, t1.label, t2.label, cdur.label, cultiv.period)
  missing.cols <- setdiff(required.cols, names(SLRmp))
  if (length(missing.cols) > 0) {
    stop("Missing columns in SLRmp: ", paste(missing.cols, collapse = ", "))
  }

  # Validate cultivation period
  if (length(cultiv.period) == 0) {
    stop("'cultiv.period' must contain at least one month column name")
  }

  # Validate save.dir if saving
  if (save.each) {
    if (missing(save.dir)) {
      stop("'save.dir' must be provided when save.each = TRUE")
    }
    if (!dir.exists(save.dir)) {
      stop("Directory does not exist: ", save.dir)
    }
  }

  # Validate year if provided
  if (!is.null(year) && (!is.numeric(year) || year < 1900 || year > 2100)) {
    warning("'year' value seems unusual: ", year)
  }

  # Check if at least one output is requested
  if (!save.each && !return.each) {
    warning("Both 'save.each' and 'return.each' are FALSE. No output will be generated.")
  }


  # ---- STEP 2: PREPARATION ----

  if (verbose) { cat("\n[1/3] Preparing data and processing all months...\n") }

  crop <- SLRmp[[crop.id]][1]
  template.rast <- terra::setValues(t1.DOY, NaN)

  # Extract raster values
  cdur.days <- terra::values(cultivation.dur, mat = FALSE)
  t1.days <- floor(terra::values(t1.DOY, mat = FALSE))
  t2.days <- floor(terra::values(t2.DOY, mat = FALSE))

  # Create unique identifiers
  pairs.pixels <- paste(t1.days, t2.days, cdur.days, sep = ":")

  # Create SLRmp identifiers
  pairs.SLRmp <- paste(
    SLRmp[[t1.label]],
    SLRmp[[t2.label]],
    SLRmp[[cdur.label]],
    sep = ":"
  )

  if (verbose) {
    cat("  Unique pixel combinations:", length(unique(pairs.pixels[!is.na(pairs.pixels)])), "\n")
    cat("  SLRmp table rows:", nrow(SLRmp), "\n")
  }


  # ---- STEP 3: RASTERIZATION (FULLY VECTORIZED) ----

  if (verbose) { cat("\n[2/3] Processing monthly SLR proportions...\n") }

  start.time <- Sys.time()

  # Find matching row for each pixel (returns row index or NA)
  match.idx <- match(pairs.pixels, pairs.SLRmp)

  # Process all months in vectorized manner
  cp.rast <- list()

  for (idx in seq_along(cultiv.period)) {

    cp <- cultiv.period[idx]

    if (verbose) {
      cat(sprintf("  [%d/%d] Processing %s\n", idx, length(cultiv.period), cp))
    }

    # Vectorized assignment: get SLR values for matched rows
    template.val <- SLRmp[[cp]][match.idx]

    # Create raster (NAs remain as NaN)
    cp.rast[[cp]] <- terra::setValues(template.rast, template.val)
  }

  elapsed <- difftime(Sys.time(), start.time, units = "secs")
  if (verbose) {
    cat(sprintf("  All months processed in %.2f seconds\n", as.numeric(elapsed)))
  }


  # ---- STEP 4: SAVE TO DISK (if requested) ----

  if (save.each) {

    if (verbose) { cat("\n[3/3] Saving rasters to disk...\n") }

    for (cp in cultiv.period) {

      # Build filename
      if (!is.null(year)) {
        file.name <- paste("SLRMonthlyProportion", crop, year, cp, sep = "_")
      } else {
        file.name <- paste("SLRMonthlyProportion", crop, cp, sep = "_")
      }

      # Add optional note
      if (!is.null(note)) {
        file.name <- paste(file.name, note, sep = "_")
      }

      # Remove spaces if requested
      if (collapse.name) {
        file.name <- gsub(" ", "", file.name)
      }

      # Full path
      full.path <- file.path(save.dir, paste0(file.name, ".tif"))

      # Write raster
      terra::writeRaster(
        x = cp.rast[[cp]],
        filename = full.path,
        overwrite = TRUE,
        datatype = datatype,
        gdal = gdal.compression
      )

      if (verbose) cat("  Saved:", basename(full.path), "\n")
    }

    if (verbose) cat("  All files saved to:", save.dir, "\n")
  }

  # ---- STEP 5: RETURN RESULTS ----

  if (return.each) {
    if (verbose) cat("\nReturning list of", length(cp.rast), "rasters\n")
    return(cp.rast)
  } else {
    if (verbose) cat("\nCompleted - no data returned\n")
    return(invisible(NULL))
  }
}

