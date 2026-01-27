#' Reproject raster to target CRS
#'
#' Reprojects a raster to match either a reference raster/vector CRS or a
#' user-specified CRS. Handles resolution preservation and resampling methods.
#'
#' @param x SpatRaster. The raster to be reprojected
#' @param target Either:
#'   - SpatRaster or SpatVector: Extract CRS from this object
#'   - Character: CRS string (PROJ4, WKT, or EPSG code like "EPSG:4326")
#'   - NULL: If NULL, must provide `crs` argument
#' @param crs Character. CRS specification if `target = NULL`. Can be:
#'   - EPSG code: "EPSG:4326", "EPSG:3857"
#'   - PROJ4 string: "+proj=utm +zone=33 +datum=WGS84"
#'   - WKT string
#' @param method Character. Resampling method:
#'   - "bilinear": For continuous data (elevation, temperature) - DEFAULT
#'   - "near": For categorical data (land use, soil type)
#'   - "cubic": Higher quality for continuous data (slower)
#'   - "cubicspline": Smoothest interpolation
#'   - "lanczos": High-quality resampling
#' @param res Numeric vector of length 1 or 2. Target resolution in units of
#'   target CRS. If NULL, keeps original resolution (transformed).
#'   Examples: `res = 30` (30m), `res = c(30, 30)`
#' @param align.reference SpatRaster. Optional reference raster to align output
#'   grid with (ensures pixel alignment)
#' @param mask.after Logical. Apply original extent as mask after reprojection?
#'   Useful to avoid edge artifacts. Default: FALSE
#' @param gdal.options Character vector. Additional GDAL warp options.
#'   Default: `c("COMPRESS=LZW", "PREDICTOR=2")`
#' @param datatype Character. Output data type: "INT2S", "FLT4S", etc.
#'   If NULL, preserves input datatype. Default: NULL
#' @param filename Character. Output filename (without path).
#'   If missing, uses "reprojected_<timestamp>.tif". Default: missing
#' @param save.dir Character. Directory path to save output file.
#'   If missing, file is kept in memory only. Default: missing
#' @param overwrite Logical. Overwrite existing file? Default: TRUE
#' @param verbose Logical. Print processing details? Default: TRUE
#'
#' @return SpatRaster in target CRS
#'
#' @details
#' **File Saving Behavior:**
#' \itemize{
#'   \item If `save.dir` is missing: Result kept in memory only
#'   \item If `save.dir` provided without `filename`: Auto-generates filename
#'   \item If both provided: Saves to `save.dir/filename`
#'   \item Creates `save.dir` if it doesn't exist
#' }
#'
#' **Common Use Cases:**
#' \itemize{
#'   \item Reproject to study area CRS: `target = study.area.raster`
#'   \item Reproject to WGS84: `crs = "EPSG:4326"`
#'   \item Reproject to UTM: `crs = "EPSG:32633"` (UTM zone 33N)
#'   \item Reproject + resample: `target = ref, res = 100`
#' }
#'
#' @examples
#' # Example 1: In-memory reprojection
#' data.reproj <- raster.reproject(
#'   x = my.raster,
#'   target = study.area
#' )
#'
#' # Example 2: Save to specific directory
#' data.reproj <- raster.reproject(
#'   x = my.raster,
#'   crs = "EPSG:32633",
#'   filename = "data_utm.tif",
#'   save.dir = "output/reprojected/"
#' )
#'
#' # Example 3: Auto-generate filename
#' data.reproj <- raster.reproject(
#'   x = my.raster,
#'   target = study.area,
#'   save.dir = "output/"
#' )
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export

raster.reproject <- function(
    x,
    target,
    crs,
    method = "bilinear",
    res = NULL,
    align.reference,
    mask.after = FALSE,
    datatype = "FLT4S",
    gdal.options = c("COMPRESS=LZW", "PREDICTOR=2"),
    filename,
    save.dir,
    overwrite = TRUE,
    verbose = TRUE
) {

  require(terra)

  # ---- INPUT VALIDATION ----
  if (verbose) cat("\n=== Raster reprojection ===\n")

  # Validate input raster
  if (!inherits(x, "SpatRaster")) {
    stop("'x' must be a SpatRaster object")
  }

  # Get source CRS
  source.crs <- terra::crs(x, proj = TRUE)

  if (verbose) {
    cat("Source CRS:",
        if (nchar(source.crs) > 80) paste0(substr(source.crs, 1, 80), "...") else source.crs,
        "\n")
    cat("Source resolution:", paste(terra::res(x), collapse = " x "),
        terra::linearUnits(x), "\n")
    cat("Source dimensions:", paste(dim(x)[1:2], collapse = " x "), "(rows x cols)\n")
  }

  # Validate method
  method <- base::match.arg(method, choices = c("bilinear", "near", "cubic", "cubicspline", "lanczos"))


  # ---- PREPARE FILE SAVING ----

  write.to.file <- FALSE
  output.path <- ""

  if (!missing(save.dir)) {

    # Ensure save.dir exists
    if (!dir.exists(save.dir)) {
      if (verbose) cat("Creating output directory:", save.dir, "\n")
      dir.create(save.dir, recursive = TRUE, showWarnings = FALSE)
    }

    # Determine filename
    if (missing(filename)) {
      # Auto-generate filename with timestamp
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      filename <- paste0("reprojected_", timestamp, ".tif")
      if (verbose) cat("Auto-generated filename:", filename, "\n")
    }

    # Validate filename has extension
    if (!grepl("\\.(tif|tiff)$", filename, ignore.case = TRUE)) {
      filename <- paste0(filename, ".tif")
      if (verbose) cat("Added .tif extension to filename\n")
    }

    # Build full output path
    output.path <- file.path(save.dir, filename)

    # Check if file exists
    if (file.exists(output.path) && !overwrite) {
      stop("Output file already exists and overwrite = FALSE: ", output.path)
    }

    write.to.file <- TRUE

    if (verbose) {
      cat("Output file:", output.path, "\n")
    }
  } else {
    if (verbose) cat("No save.dir specified - result will be kept in memory\n")
  }


  # ---- DETERMINE TARGET CRS ----

  target.crs <- NULL

  # Case 1: Extract from target object
  if (!missing(target)) {

    if (inherits(target, "SpatRaster")) {
      target.crs <- terra::crs(target, proj = TRUE)
      if (verbose) cat("Target CRS source: Reference SpatRaster\n")

    } else if (inherits(target, "SpatVector")) {
      target.crs <- terra::crs(target, proj = TRUE)
      if (verbose) cat("Target CRS source: Reference SpatVector\n")

    } else if (is.character(target) && length(target) == 1) {
      target.crs <- target
      if (verbose) cat("Target CRS source: Character string from 'target' argument\n")

    } else {
      stop("'target' must be SpatRaster, SpatVector, or character CRS string")
    }
  }

  # Case 2: Use crs argument
  if (is.null(target.crs) && !missing(crs)) {
    target.crs <- crs
    if (verbose) cat("Target CRS source: 'crs' argument\n")
  }

  # Case 3: No CRS specified
  if (is.null(target.crs)) {
    stop("Must provide either 'target' object or 'crs' argument")
  }

  # Validate target CRS
  tryCatch({
    test <- terra::rast(crs = target.crs)
  }, error = function(e) {
    stop("Invalid target CRS specification: ", target.crs, "\n", e$message)
  })

  if (verbose) {
    cat("Target CRS:", if (nchar(target.crs) > 80) paste0(substr(target.crs, 1, 80), "...") else target.crs, "\n")
  }


  # ---- CHECK IF REPROJECTION NEEDED ----

  if (terra::same.crs(source.crs, target.crs)) {

    if (verbose) {
      cat("> Source and target CRS are identical\n")
    }

    # Check if resolution adjustment needed
    if (!is.null(res) || !missing(align.reference)) {
      if (verbose) cat("> Proceeding with resolution/alignment adjustment only\n")
    } else {
      if (verbose) cat("> No reprojection needed, returning original raster\n")

      # Save original if requested
      if (write.to.file) {
        if (verbose) cat("Saving original raster to:", output.path, "\n")
        terra::writeRaster(
          x = x,
          filename = output.path,
          overwrite = overwrite,
          gdal = gdal.options,
          datatype = if (!is.null(datatype)) datatype else terra::datatype(x)
        )
        if (verbose) cat("> File saved successfully\n")
      }

      cat("===========================\n\n")
      return(x)
    }
  }


  # ---- PREPARE REPROJECTION PARAMETERS ----

  # Determine target resolution
  if (!is.null(res)) {

    if (length(res) == 1) {
      target.res <- c(res, res)
    } else if (length(res) == 2) {
      target.res <- res
    } else {
      stop("'res' must be numeric vector of length 1 or 2")
    }

    if (verbose) {
      cat("Target resolution:", paste(target.res, collapse = " x "), "\n")
    }

  } else {
    target.res <- NULL
    if (verbose) cat("Target resolution: Preserve original (transformed)\n")
  }

  # Check alignment reference
  if (!missing(align.reference)) {

    if (!inherits(align.reference, "SpatRaster")) {
      stop("'align.reference' must be a SpatRaster")
    }

    if (!terra::same.crs(align.reference, target.crs)) {
      stop("'align.reference' must have same CRS as target")
    }

    if (verbose) cat("Grid alignment: Matching reference raster\n")
  }

  if (verbose) cat("Resampling method:", method, "\n")


  # ---- PERFORM REPROJECTION ----

  if (verbose) cat("\nReprojecting...\n")

  start.time <- Sys.time()

  # Determine if we're using alignment
  use.alignment <- !missing(align.reference)

  # Execute reprojection based on scenario
  if (use.alignment) {

    # Case A: Align to reference raster
    if (verbose) cat("Using reference raster as template for alignment...\n")

    if (write.to.file) {
      result <- terra::project(
        x = x,
        y = align.reference,
        method = method,
        align = TRUE,
        filename = output.path,
        overwrite = overwrite,
        gdal = gdal.options,
        datatype = if (!is.null(datatype)) datatype else terra::datatype(x)
      )
    } else {
      result <- terra::project(
        x = x,
        y = align.reference,
        method = method,
        align = TRUE
      )
    }

  } else if (!is.null(target.res)) {

    # Case B: Reproject with specific resolution
    if (verbose) cat("Reprojecting with specified resolution...\n")

    if (write.to.file) {
      result <- terra::project(
        x = x,
        y = target.crs,
        res = target.res,
        method = method,
        filename = output.path,
        overwrite = overwrite,
        gdal = gdal.options,
        datatype = if (!is.null(datatype)) datatype else terra::datatype(x)
      )
    } else {
      result <- terra::project(
        x = x,
        y = target.crs,
        res = target.res,
        method = method
      )
    }

  } else {

    # Case C: Simple reprojection (preserve transformed resolution)
    if (verbose) cat("Reprojecting with preserved resolution...\n")

    if (write.to.file) {
      result <- terra::project(
        x = x,
        y = target.crs,
        method = method,
        filename = output.path,
        overwrite = overwrite,
        gdal = gdal.options,
        datatype = if (!is.null(datatype)) datatype else terra::datatype(x)
      )
    } else {
      result <- terra::project(
        x = x,
        y = target.crs,
        method = method
      )
    }
  }

  elapsed <- difftime(Sys.time(), start.time, units = "secs")

  if (verbose) {
    cat(sprintf("> Reprojection completed in %.2f seconds\n", as.numeric(elapsed)))
    cat("Output resolution:", paste(round(terra::res(result), 3), collapse = " x "),
        terra::linearUnits(result), "\n")
    cat("Output dimensions:", paste(dim(result)[1:2], collapse = " x "), "(rows x cols)\n")
    cat("Output extent:", paste(round(as.vector(terra::ext(result)), 2), collapse = ", "), "\n")
  }


  # ---- OPTIONAL MASKING ----

  if (mask.after) {

    if (verbose) cat("\nApplying original extent mask...\n")

    # Reproject original extent to target CRS
    orig.extent <- terra::ext(x)
    orig.vect <- terra::as.polygons(orig.extent, crs = source.crs)
    orig.vect.reproj <- terra::project(orig.vect, target.crs)

    # Mask
    result <- terra::mask(result, orig.vect.reproj)

    if (verbose) cat("> Mask applied\n")

    # If masking was applied AFTER file was written, re-save
    if (write.to.file) {
      if (verbose) cat("Re-saving masked result to file...\n")
      terra::writeRaster(
        x = result,
        filename = output.path,
        overwrite = TRUE,
        gdal = gdal.options,
        datatype = if (!is.null(datatype)) datatype else terra::datatype(result)
      )
      if (verbose) cat("> Masked file saved\n")
    }
  }


  # ---- FILE SAVING CONFIRMATION ----

  if (write.to.file) {
    if (file.exists(output.path)) {
      file.size.mb <- file.size(output.path) / 1024^2
      if (verbose) {
        cat("\n> File saved successfully\n")
        cat("  Path:", output.path, "\n")
        cat("  Size:", sprintf("%.2f MB", file.size.mb), "\n")
      }
    } else {
      warning("File was not created: ", output.path)
    }
  }


  # ---- FINALIZE ----

  if (verbose) cat("===========================\n\n")

  return(result)
}
