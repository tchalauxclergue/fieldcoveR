#' Calculate Cultivation Duration Between Two DOY Dates
#'
#' @param t1.DOY Numeric vector or SpatRaster. Day of Year for first date (e.g., seeding)
#' @param t2.DOY Numeric vector or SpatRaster. Day of Year for second date (e.g., harvest)
#' @param t2.year Integer. Year of the second date
#' @param force.winter Logical or NULL.
#'   - NULL (default): Automatic detection based on DOY comparison
#'   - TRUE: Force winter crop calculation (crosses year boundary)
#'   - FALSE: Force spring crop calculation (same year)
#' @param winter.threshold Integer. DOY threshold for automatic winter detection when both dates > threshold. Default: 180
#' @param inclusive Logical. Include the last day in duration? Default: FALSE
#' @param turbo Logical. Use turbo mode for raster processing? Default: FALSE
#' @param floor.days Logical. Floor DOY values to integers? Default: TRUE
#' @param output.file Character. Optional output file path
#' @param datatype Character. Raster datatype. Default: "FLT4S"
#' @param gdal.compression Character vector. GDAL compression options
#' @param return Logical. Return the result? Default: TRUE
#'
#' @details
#' The function handles three scenarios:
#'
#' **Automatic Detection (force.winter = NULL):**
#' - Winter crop: t2.DOY < t1.DOY OR both dates > winter.threshold
#' - Spring crop: all other cases
#'
#' **Examples:**
#' - Seeding DOY 257 (2001), Harvest DOY 196 (2002) → Winter (196 < 257)
#' - Seeding DOY 266 (2021), Harvest DOY 275 (2022) → Winter (both > 180)
#' - Seeding DOY 100 (2001), Harvest DOY 250 (2001) → Spring (250 > 100, neither > 180)
#'
#' @return Numeric vector or SpatRaster with duration in days
#'
#' @examples
#' # Vector example - normal winter crop
#' duration <- cultivation.duration(
#'   t1.DOY = 257,
#'   t2.DOY = 196,
#'   t2.year = 2002
#' )
#' # Result: 305 days
#'
#' # Vector example - late winter crop (problematic case)
#' duration <- cultivation.duration(
#'   t1.DOY = 266,
#'   t2.DOY = 275,
#'   t2.year = 2022,
#'   force.winter = NULL  # Will auto-detect as winter (both > 180)
#' )
#' # Result: 375 days (not 9 days!)
#'
#' # Force winter calculation
#' duration <- cultivation.duration(
#'   t1.DOY = 266,
#'   t2.DOY = 275,
#'   t2.year = 2022,
#'   force.winter = TRUE
#' )
#' # Result: 375 days
#'
#' # Raster example
#' seeding.doy <- terra::rast("seeding_2001.tif")
#' harvest.doy <- terra::rast("harvest_2002.tif")
#'
#' duration.raster <- cultivation.duration(
#'   t1.DOY = seeding.doy,
#'   t2.DOY = harvest.doy,
#'   t2.year = 2002,
#'   force.winter = NULL,  # Automatic detection
#'   output.file = "duration_2002.tif"
#' )
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
cultivation.duration <- function(
    t1.DOY,
    t2.DOY,
    t2.year,
    force.winter = NULL,
    winter.threshold = 180,
    inclusive = FALSE,
    turbo = FALSE,
    floor.days = TRUE,
    output.file,
    datatype = "FLT4S",
    gdal.compression = c("COMPRESS=LZW", "PREDICTOR=2"),
    return = TRUE
) {

  require(terra)

  # ---- INPUT VALIDATION ----
  # Check class compatibility
  is.raster.t1 <- base::inherits(t1.DOY, "SpatRaster")
  is.raster.t2 <- base::inherits(t2.DOY, "SpatRaster")

  if (is.raster.t1 != is.raster.t2) {
    stop("t1.DOY and t2.DOY must have the same class (both rasters or vectors)")
  }

  # Validate year
  if (missing(t2.year)) {
    stop("'t2.year' is required")
  }

  # Validate force.winter
  if (!is.null(force.winter)) {
    if (!is.logical(force.winter)) {
      stop("'force.winter' must be TRUE, FALSE, or NULL (automatic detection)")
    }
  }


  # Last day of the previous year
  last.day <- as.integer(format(as.Date(paste0(t2.year - 1, "-12-31")), "%j"))
  if (floor.days) {
    last.day <- base::floor(last.day)
  }

  # Vector calculation
  if (!is.raster.t1) {

    # Floor rasters
    if (floor.days) {
      t1.DOY <- t1.DOY
      t2.DOY <- t2.DOY
    }

    # Determine if winter crop
    if (is.null(force.winter)) {
      # Automatic detection: winter if t2 < t1 OR both in late season
      is.winter <- (t2.DOY < t1.DOY) | ((t1.DOY > winter.threshold) & (t2.DOY > winter.threshold))
    } else {
      # Forced mode
      is.winter <- rep(force.winter, length(t1.DOY))
    }

    # Calculate duration
    resu <- ifelse(
      is.winter,
      last.day - t1.DOY + t2.DOY, # Winter crop: cross year boundary
      t2.DOY - t1.DOY             # Spring crop: same year
    )

    if (inclusive) {
      resu <- resu + 1
    }

  }

  # Calculation
  if (is.raster.t1 && is.raster.t2) {

    if (turbo) {

      # TURBO MODE: Extract values
      resu <- terra::rast(t1.DOY)

      # Value extraction
      v1 <- terra::values(t1.DOY, mat = FALSE)
      v2 <- terra::values(t2.DOY, mat = FALSE)

      # Floor values
      if (floor.days) {
        v1 <- base::floor(v1)
        v2 <- base::floor(v2)
      }

      # Determine if winter crop
      if (is.null(force.winter)) {
        # Automatic detection
        is.winter <- (v2 < v1) | ((v1 > winter.threshold) & (v2 > winter.threshold))
      } else {
        # Forced mode
        is.winter <- rep(force.winter, length(v1))
      }

      # Calculate duration
      dur.val <- ifelse(
        is.winter,
        last.day - v1 + v2,  # Winter crop calculation
        v2 - v1              # Spring crop calculation
      )

      if (inclusive) {
        dur.val <- dur.val + 1
      }

      # Reconstruct raster
      resu <- terra::setValues(resu, dur.val)

    } else {

      # STANDARD MODE: Direct raster calculation

      if (floor.days) {
        t1.DOY <- terra::floor(t1.DOY)
        t2.DOY <- terra::floor(t2.DOY)
      }

      # Determine if winter crop
      if (is.null(force.winter)) {
        # Automatic detection with improved logic
        is.winter <- (t2.DOY < t1.DOY) |
          ((t1.DOY > winter.threshold) & (t2.DOY > winter.threshold))
      } else {
        # Forced mode
        is.winter <- force.winter
      }

      # Calculate duration using ifel for both conditions
      resu <- terra::ifel(
        is.winter,
        last.day - t1.DOY + t2.DOY,  # Winter crop calculation
        t2.DOY - t1.DOY              # Spring crop calculation
      )

      if (inclusive) {
        resu <- resu + 1
      }

    }
  }

  # write raster directly to file
  if (!missing(output.file)) {
    terra::writeRaster(
      x = resu,
      filename = output.file,
      overwrite = TRUE,
      datatype = datatype,
      gdal = gdal.compression  # OPTIMIZATION 4: Compression
    )

  }

  if (return) {
    return(resu)
  }
}
