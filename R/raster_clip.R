#' Clip Raster by Another Raster or Vector
#'
#' @description
#' Clips a raster using either another raster (extent and/or mask) or a vector shapefile.
#' The function handles automatic format detection and provides two clipping methods:
#' extent-based (fast) or mask-based (precise).
#'
#' **Important**: This function requires that all inputs share the same CRS.
#' Use a separate reprojection function before clipping if needed.
#'
#' @param x SpatRaster or character. Raster to clip, or path to a raster file.
#'   Supported formats: .tif, .tiff, .img, .nc, .grd
#' @param clip.by SpatRaster, SpatVector, or character. Clipping object:
#'   - **SpatRaster** or path to raster: clips by raster extent and/or mask
#'   - **SpatVector** or path to vector: clips by vector boundary
#'   - Supported vector formats: .shp, .gpkg, .geojson, .kml
#' @param method Character. Clipping method (default: "mask"):
#'   - `"extent"`: Crop to bounding box only (fast, rectangular output)
#'   - `"mask"`: Crop + mask (slower, precise boundary with NA outside)
#'   - `"crop"`: Alias for "extent"
#' @param snap Character. Snapping method for cropping (default: "near"):
#'   - `"near"`: Snap to nearest cell boundary
#'   - `"in"`: Snap inward (smaller extent)
#'   - `"out"`: Snap outward (larger extent)
#' @param touches Logical. Should cells that touch the vector boundary be included?
#'   **Only applies to vector clipping** (ignored for raster clipping).
#'   Default: FALSE
#' @param inverse Logical. Inverse mask operation?
#'   - `FALSE` (default): Keep values inside clip boundary, set outside to NA
#'   - `TRUE`: Keep values outside clip boundary, set inside to NA
#' @param updatevalue Numeric. Value to assign to masked cells (default: NaN).
#'   Common values: NA, NaN, 0, -9999
#' @param align.to.clip Logical. Should output grid be aligned to clip raster grid?
#'   **Only applies to raster clipping** (ignored for vector clipping).
#'   Uses nearest-neighbor resampling if TRUE. Default: FALSE
#' @param filename Character. Output filename (without path).
#'   Required if `save.dir` is provided. Example: "clipped_raster.tif"
#' @param save.dir Character. Directory path where output file will be saved.
#'   Required if `filename` is provided. Directory must exist or will be created.
#' @param overwrite Logical. Overwrite existing output file? Default: TRUE
#' @param datatype Character. Output data type (default: "FLT4S").
#'   Options: "INT1U", "INT2S", "INT4S", "FLT4S", "FLT8S"
#'   - INT1U: 0-255 (unsigned byte)
#'   - INT2S: -32,768 to 32,767 (signed 16-bit integer)
#'   - INT4S: ±2.1 billion (signed 32-bit integer)
#'   - FLT4S: 32-bit float (recommended for most cases)
#'   - FLT8S: 64-bit double (high precision, larger files)
#' @param gdal.options Character vector. GDAL creation options for compression and performance.
#'   Default: `c("COMPRESS=LZW", "PREDICTOR=2")` (lossless compression)
#'   Common options:
#'   - Compression: "COMPRESS=LZW", "COMPRESS=DEFLATE", "COMPRESS=NONE"
#'   - Predictor: "PREDICTOR=2" (for integer/float data), "PREDICTOR=3" (for float only)
#'   - Tiling: "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"
#' @param verbose Logical. Print progress messages and diagnostics? Default: TRUE
#' @param return.result Logical. Return the clipped raster to R environment?
#'   - `TRUE` (default): Return SpatRaster object
#'   - `FALSE`: Return NULL invisibly (useful for batch processing to save memory)
#'
#' @return
#' If `return.result = TRUE`: A SpatRaster object containing the clipped raster.
#' If `return.result = FALSE`: Returns NULL invisibly (file is still saved if specified).
#'
#' @details
#' ## **Clipping Methods**
#'
#' ### Method 1: "extent" (Fast)
#' - Crops raster to rectangular bounding box of clip object
#' - No masking applied - all cells in extent are preserved
#' - **Use when:** You need fast processing or rectangular output is acceptable
#' - **Speed:** ⚡⚡⚡ Very fast
#'
#' ### Method 2: "mask" (Precise)
#' - First crops to extent (for efficiency)
#' - Then masks to exact boundary (sets outside values to NA/NaN)
#' - **Use when:** You need precise boundary clipping
#' - **Speed:** ⚡⚡ Fast (crop reduces data before masking)
#'
#' ## **Raster vs Vector Clipping**
#'
#' ### Raster Clipping
#' When `clip.by` is a SpatRaster:
#' - Uses raster values as mask (NA values define boundary)
#' - Parameter `align.to.clip` is available (aligns output grid to clip raster)
#' - Parameter `touches` is ignored (not applicable)
#'
#' ### Vector Clipping
#' When `clip.by` is a SpatVector:
#' - Uses vector geometry as boundary
#' - Parameter `touches` is available (includes cells touching boundary)
#' - Parameter `align.to.clip` is ignored (not applicable)
#'
#' ## **CRS Requirements**
#' - All inputs **must** share the same Coordinate Reference System (CRS)
#' - Function will stop with detailed error if CRS mismatch is detected
#' - **Solution:** Reproject inputs before clipping using:
#'   - `CoveR::raster.reproject()` for single rasters
#'   - `CoveR::raster.reproject.batch()` for multiple rasters
#'   - `terra::project()` as alternative
#'
#' ## **File Saving**
#' - Both `filename` and `save.dir` must be provided together
#' - If only one is provided, no file is saved (warning issued)
#' - Output path is constructed as: `file.path(save.dir, filename)`
#' - File size is reported after successful save
#'
#' ## **Performance Tips**
#' 1. **Large Rasters:**
#'    - Always provide `filename` and `save.dir` to write directly to disk
#'    - Set `return.result = FALSE` if you don't need the object in R
#'    - This prevents memory issues with large datasets
#'
#' 2. **Batch Processing:**
#'    - Use `return.result = FALSE` to save memory
#'    - Set `verbose = FALSE` for cleaner console output
#'    - Consider parallel processing for many files
#'
#' 3. **Optimization:**
#'    - If clip boundary is small relative to input raster, use method = "extent" first
#'    - Then apply method = "mask" on the cropped result
#'    - This two-step approach is faster for large rasters with small clip areas
#'
#' 4. **Compression:**
#'    - Default LZW compression provides good balance of size/speed
#'    - For maximum compression: `gdal.options = c("COMPRESS=DEFLATE", "ZLEVEL=9")`
#'    - For maximum speed: `gdal.options = c("COMPRESS=NONE")`
#'
#' @section Parameter Interaction Notes:
#' - `touches`: Only used when `clip.by` is a vector (ignored for raster clipping)
#' - `align.to.clip`: Only used when `clip.by` is a raster (ignored for vector clipping)
#' - `snap`: Used in cropping step for both raster and vector clipping
#' - `inverse`: Used in masking step for both raster and vector clipping
#' - `filename` and `save.dir`: Must both be provided or both omitted
#'
#' @examples
#' \dontrun{
#' # ============================================
#' # Example 1: Clip by Raster Mask
#' # ============================================
#'
#' # Load data
#' precip <- terra::rast("data/precipitation_monthly.tif")
#' watershed <- terra::rast("data/watershed_mask.tif")
#'
#' # Clip with mask method (precise boundary)
#' precip.clipped <- raster.clip(
#'   x = precip,
#'   clip.by = watershed,
#'   method = "mask",
#'   filename = "precip_watershed.tif",
#'   save.dir = "output/",
#'   verbose = TRUE
#' )
#'
#' # Plot result
#' terra::plot(precip.clipped, main = "Precipitation - Watershed Only")
#'
#'
#' # ============================================
#' # Example 2: Clip by Shapefile (Vector)
#' # ============================================
#'
#' # Load vector boundary
#' basin <- terra::vect("data/basin_boundary.shp")
#'
#' # Clip with touches = TRUE (include edge cells)
#' precip.basin <- raster.clip(
#'   x = precip,
#'   clip.by = basin,
#'   method = "mask",
#'   touches = TRUE,
#'   filename = "precip_basin.tif",
#'   save.dir = "output/"
#' )
#'
#'
#' # ============================================
#' # Example 3: Fast Extent-Only Clipping
#' # ============================================
#'
#' # Quick rectangular crop (no masking)
#' precip.extent <- raster.clip(
#'   x = "data/precipitation_monthly.tif",  # Can use file path
#'   clip.by = "data/study_area.shp",       # Can use file path
#'   method = "extent",                      # Fast method
#'   filename = "precip_extent.tif",
#'   save.dir = "output/"
#' )
#'
#'
#' # ============================================
#' # Example 4: Inverse Mask (Keep Outside)
#' # ============================================
#'
#' # Remove values inside polygon, keep outside
#' precip.outside <- raster.clip(
#'   x = precip,
#'   clip.by = basin,
#'   method = "mask",
#'   inverse = TRUE,           # Invert the mask
#'   updatevalue = -9999,      # Custom NA value
#'   filename = "precip_outside_basin.tif",
#'   save.dir = "output/"
#' )
#'
#'
#' # ============================================
#' # Example 5: Align Grid to Reference Raster
#' # ============================================
#'
#' # Align output grid to match reference raster
#' precip.aligned <- raster.clip(
#'   x = precip,
#'   clip.by = watershed,
#'   method = "mask",
#'   align.to.clip = TRUE,     # Align to watershed grid
#'   filename = "precip_aligned.tif",
#'   save.dir = "output/"
#' )
#'
#'
#' # ============================================
#' # Example 6: Memory-Efficient Batch Processing
#' # ============================================
#'
#' # Process many files without loading into R
#' input.files <- list.files("data/monthly/", pattern = "\\.tif$", full.names = TRUE)
#' clip.mask <- terra::rast("data/watershed.tif")
#'
#' for (f in input.files) {
#'   out.name <- paste0("clipped_", basename(f))
#'
#'   raster.clip(
#'     x = f,
#'     clip.by = clip.mask,
#'     method = "mask",
#'     filename = out.name,
#'     save.dir = "output/monthly/",
#'     return.result = FALSE,  # Don't load into R (save memory)
#'     verbose = FALSE          # Quiet mode
#'   )
#' }
#'
#'
#' # ============================================
#' # Example 7: High-Precision Output
#' # ============================================
#'
#' # Save with maximum precision and compression
#' temp.clipped <- raster.clip(
#'   x = temperature.raster,
#'   clip.by = study.area,
#'   method = "mask",
#'   datatype = "FLT8S",       # 64-bit precision
#'   gdal.options = c(
#'     "COMPRESS=DEFLATE",
#'     "ZLEVEL=9",              # Maximum compression
#'     "PREDICTOR=3",           # Float predictor
#'     "TILED=YES"              # Tiled format
#'   ),
#'   filename = "temperature_high_precision.tif",
#'   save.dir = "output/"
#' )
#'
#'
#' # ============================================
#' # Example 8: Workflow with CRS Check
#' # ============================================
#'
#' # Complete workflow with CRS handling
#' data.rast <- terra::rast("data/input.tif")
#' clip.vect <- terra::vect("data/boundary.shp")
#'
#' # Check CRS
#' if (!terra::same.crs(data.rast, clip.vect)) {
#'   cat("Reprojecting vector to match raster CRS...\n")
#'   clip.vect <- terra::project(clip.vect, data.rast)
#' }
#'
#' # Now clip safely
#' result <- raster.clip(
#'   x = data.rast,
#'   clip.by = clip.vect,
#'   method = "mask",
#'   filename = "result.tif",
#'   save.dir = "output/"
#' )
#' }
#'
#' @seealso
#' - \code{\link[CoveR]{raster.reproject}} for CRS transformation
#' - \code{\link[CoveR]{raster.reproject.batch}} for batch reprojection
#' - \code{\link[terra]{crop}} for cropping operations
#' - \code{\link[terra]{mask}} for masking operations
#' - \code{\link[terra]{project}} for CRS reprojection
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
raster.clip <- function(
    x,
    clip.by,
    method = "mask",
    snap = "near",
    touches = FALSE,
    inverse = FALSE,
    updatevalue = NaN,
    align.to.clip = FALSE,
    filename,
    save.dir,
    overwrite = TRUE,
    datatype = "FLT4S",
    gdal.options = c("COMPRESS=LZW", "PREDICTOR=2"),
    verbose = TRUE,
    return.result = TRUE
) {

  require(terra)

  # ---- VALIDATION ----

  # Validate method
  method <- match.arg(method, choices = c("mask", "extent", "crop"))

  if (method == "crop") method <- "extent"

  if (verbose) {
    cat("\n=== Raster clipping ===\n")
  }

  # Load input raster if path
  if (is.character(x)) {
    if (verbose) cat("Loading input raster:", basename(x), "\n")
    x <- terra::rast(x)
  }

  if (!inherits(x, "SpatRaster")) {
    stop("'x' must be a SpatRaster or path to raster file")
  }

  # Load clip object if path
  if (is.character(clip.by)) {
    if (verbose) cat("Loading clip object:", basename(clip.by), "\n")

    # Detect if vector or raster
    ext <- tolower(tools::file_ext(clip.by))

    if (ext %in% c("shp", "gpkg", "geojson", "kml")) {
      clip.by <- terra::vect(clip.by)
    } else if (ext %in% c("tif", "tiff", "img", "nc", "grd")) {
      clip.by <- terra::rast(clip.by)
    } else {
      stop("Unrecognized file format for clip.by: ", ext)
    }
  }

  # Determine clip type
  is.raster.clip <- inherits(clip.by, "SpatRaster")
  is.vector.clip <- inherits(clip.by, "SpatVector")

  if (!is.raster.clip && !is.vector.clip) {
    stop("'clip.by' must be a SpatRaster, SpatVector, or path to raster/vector file")
  }

  # File saving validation
  if (!missing(save.dir) & !missing(filename)) {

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
    write.to.file <- FALSE

    if (!missing(save.dir) || !missing(filename)) {
      warning("Both 'filename' and 'save.dir' must be provided to save output. File will not be saved.")
    }
  }


  # ---- CRS CHECK ----

  if (!terra::same.crs(x, clip.by)) {
    stop(
      "CRS mismatch detected. All inputs must share the same CRS.\n",
      "  Input raster CRS: ", terra::crs(x, proj = TRUE), "\n",
      "  Clip object CRS: ", terra::crs(clip.by, proj = TRUE), "\n\n",
      "Please reproject one of the inputs before clipping.\n",
      "Tip: Use CoveR::raster.reproject() and/or CoveR::raster.reproject.batch(), terra::project() or a dedicated reprojection function."
    )
  }

  if (verbose) {
    cat("CRS check: OK\n")
  }


  # ---- CLIPPING: RASTER METHOD ----

  if (is.raster.clip) {

    if (verbose) {
      cat("Clipping method: RASTER\n")
      cat("  - Method:", method, "\n")
      cat("  - Align to clip:", align.to.clip, "\n")
      if (touches) {
        cat("  - Note: 'touches' parameter ignored for raster clipping\n")
      }
      cat("\n")
    }

    # Step 1: Crop to extent
    if (verbose) cat("Step 1: Cropping to extent...\n")

    result <- terra::crop(
      x = x,
      y = clip.by,
      snap = snap
    )

    if (verbose) cat("> Cropped\n")

    # Step 2: Apply mask if requested
    if (method == "mask") {
      if (verbose) cat("Step 2: Applying mask...\n")

      # Align grids if requested
      if (align.to.clip) {
        if (verbose) cat("  - Aligning grids...\n")
        result <- terra::resample(result, clip.by, method = "near")
      }

      result <- terra::mask(
        x = result,
        mask = clip.by,
        inverse = inverse,
        updatevalue = updatevalue
      )

      if (verbose) cat("> Masked\n")
    }

  }


  # ---- CLIPPING: VECTOR METHOD ----

  if (is.vector.clip) {

    if (verbose) {
      cat("Clipping method: VECTOR\n")
      cat("  - Method:", method, "\n")
      cat("  - Touches:", touches, "\n")
      cat("  - Inverse:", inverse, "\n")
      if (align.to.clip) {
        cat("  - Note: 'align.to.clip' parameter ignored for vector clipping\n")
      }
      cat("\n")
    }

    # Step 1: Crop to extent (fast)
    if (verbose) cat("Step 1: Cropping to vector extent...\n")

    result <- terra::crop(
      x = x,
      y = clip.by,
      snap = snap
    )

    if (verbose) cat("> Cropped\n")

    # Step 2: Apply mask if requested
    if (method == "mask") {
      if (verbose) cat("Step 2: Masking by vector boundary...\n")

      result <- terra::mask(
        x = result,
        mask = clip.by,
        inverse = inverse,
        updatevalue = updatevalue,
        touches = touches
      )

      if (verbose) cat("> Masked\n")
    }
  }


  # ---- FILE SAVING ----

  if (write.to.file) {

    if (verbose) cat("\nWriting to disk:", basename(output.path), "\n")

    terra::writeRaster(
      x = result,
      filename = output.path,
      overwrite = overwrite,
      datatype = datatype,
      gdal = gdal.options
    )

    file.size.mb <- file.size(output.path) / 1024^2

    if (verbose) {
      cat("\n> File saved successfully\n")
      cat("  Path:", output.path, "\n")
      cat("  Size:", sprintf("%.2f MB", file.size.mb), "\n")
    }

  } else {
    if (verbose) cat("\nFile not saved (no output path specified)\n")
  }


  if (verbose) cat("===========================\n\n")

  if (return.result) {
    return(result)
  } else {
    return(invisible(NULL))
  }
}
