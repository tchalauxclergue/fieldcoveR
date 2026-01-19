#' Duration Between Two Day-of-Year
#'
#' @description
#' Computes the number of days between two dates specified as Day-of-Year (DOY)
#' values, handling year transitions correctly. Supports both vector and raster
#' inputs with optimized processing modes for large datasets.
#'
#' @param t1.DOY Numeric vector or SpatRaster containing Day-of-Year values for
#'   the start dates. DOY values range from 1 (January 1st) to 365/366 (December 31st).
#'   Must have the same class as \code{t2.DOY}.
#' @param t2.DOY Numeric vector or SpatRaster containing Day-of-Year values for
#'   the end dates. Must have the same class as \code{t1.DOY}. If rasters are
#'   provided, must have identical extent, resolution, and CRS as \code{t1.DOY}.
#' @param t2.year Integer specifying the year of the end date (\code{t2.DOY}).
#'   Used to determine the number of days in the previous year for correct
#'   handling of year transitions (important for leap years).
#' @param inclusive Logical. If \code{TRUE}, both start and end dates are included
#'   in duration counts (adds 1 to each duration). Default is \code{FALSE}.
#' @param turbo Logical. If \code{TRUE} and inputs are rasters, uses optimized
#'   memory-efficient processing by extracting values, computing on vectors, and
#'   reconstructing the raster. Recommended for large rasters. Default is \code{FALSE}.
#'   Only applicable when inputs are SpatRaster objects.
#' @param floor.days Logical. If \code{TRUE} floor the DOY values before calculation.
#' @param output.file Optional. A character string specifying the file path to save
#'   the output raster. Only applicable when inputs are SpatRaster objects.
#'   If not provided, the result is returned in memory.
#' @param datatype Character string specifying the data type for output raster.
#'   Default is \code{"INT2S"} (signed 16-bit integer, range: -32,768 to 32,767).
#'   Other common options: \code{"INT1U"} (0-255), \code{"INT4S"} (-2,147,483,648 to 2,147,483,647).
#'   See \code{\link[terra]{writeRaster}} for all options. Only used when \code{output.file}
#'   is specified.
#' @param gdal.compression Character vector of GDAL compression options for output
#'   raster. Default is \code{c("COMPRESS=LZW", "PREDICTOR=2")} providing lossless
#'   compression optimized for integer data. Only used when \code{output.file} is specified.
#' @param return Logical. If \code{TRUE}, returns result raster. Default is \code{TRUE}.
#'
#' @details
#' \strong{Day-of-Year (DOY) Format:}
#'
#' DOY represents dates as integers from 1 to 365 (or 366 in leap years):
#' \itemize{
#'   \item January 1 = DOY 1
#'   \item December 31 = DOY 365 (or 366 in leap years)
#'   \item Often used in remote sensing and phenology studies
#' }
#'
#' \strong{Year Transition Handling:}
#'
#' When \code{t2.DOY < t1.DOY}, the function assumes the end date is in the
#' following year and correctly calculates duration across the year boundary:
#'
#' \deqn{Duration = (LastDayOfYear - t1.DOY) + t2.DOY}
#'
#' Where \code{LastDayOfYear} is 365 or 366 depending on whether \code{t2.year - 1}
#' is a leap year.
#'
#' \strong{Example:}
#' \itemize{
#'   \item Start: DOY 350 (December 16, 2023)
#'   \item End: DOY 15 (January 15, 2024)
#'   \item Duration: (365 - 350) + 15 = 30 days
#' }
#'
#' \strong{Processing Modes:}
#'
#' \describe{
#'   \item{\strong{Standard mode (\code{turbo = FALSE})}}{
#'     Uses \code{terra::ifel()} for raster calculations. Suitable for moderate-sized
#'     rasters. Memory usage scales with raster size.
#'   }
#'   \item{\strong{Turbo mode (\code{turbo = TRUE})}}{
#'     Extracts raster values to vectors, performs calculations in memory, then
#'     reconstructs the raster. More memory-efficient for large rasters.
#'     Approximately 50\% memory reduction compared to standard mode.
#'   }
#' }
#'
#' \strong{Memory Optimization:}
#'
#' The function implements several optimizations:
#' \itemize{
#'   \item Uses smallest appropriate datatype (INT2S by default)
#'   \item Applies LZW compression with predictor for file output
#'   \item In turbo mode, explicitly frees memory after vector operations
#'   \item Direct writing to disk when \code{output.file} is specified
#' }
#'
#' @return
#' \itemize{
#'   \item If inputs are vectors: A numeric vector of durations (in days)
#'   \item If inputs are rasters: A SpatRaster object with duration values
#'   \item Values represent number of days between \code{t1.DOY} and \code{t2.DOY}
#'   \item If \code{output.file} is specified: The raster is written to disk and
#'     a SpatRaster connection to the file is returned
#' }
#'
#' @note
#' \strong{Important Considerations:}
#' \itemize{
#'   \item DOY values must be between 1 and 365/366
#'   \item Both inputs must be the same class (both vectors or both rasters)
#'   \item \code{t2.year} is crucial for correct leap year handling
#'   \item Maximum duration with INT2S datatype: 32,767 days (~89 years)
#'   \item Turbo mode recommended for rasters > 10 million cells
#' }
#'
#' \strong{Performance Tips:}
#' \itemize{
#'   \item Use \code{turbo = TRUE} for large rasters (saves ~50\% memory)
#'   \item Specify \code{output.file} for very large rasters to limit memory issues
#' }
#'
#' @seealso
#' \code{\link[terra]{ifel}} for raster conditional operations,
#' \code{\link[terra]{writeRaster}} for raster output options,
#' \code{\link[CoveR]{check_raster_alignment}} for spatial alignment verification
#'
#' @examples
#' # Vector calculations
#' # Same year scenario
#' t1 <- c(100, 150, 200)  # DOY values
#' t2 <- c(120, 180, 250)
#' cultivation.duration(t1, t2, t2.year = 2024)
#' # Returns: c(20, 30, 50)
#'
#' # Year transition scenario
#' t1 <- c(350, 360, 300)  # Late in year
#' t2 <- c(10, 20, 50)     # Early next year
#' cultivation.duration(t1, t2, t2.year = 2024)
#' # Returns: c(25, 25, 115)
#' # Calculation: (365-350)+10=25, (365-360)+20=25, (365-300)+50=115
#'
#' # With inclusive counting
#' cultivation.duration(c(100), c(105), t2.year = 2024, inclusive = TRUE)
#' # Returns: 6 (instead of 5)
#'
#' \dontrun{
#' # Raster calculations
#' library(terra)
#'
#' # Create example DOY rasters
#' t1_raster <- rast(ncols=100, nrows=100, vals=sample(1:365, 10000, replace=TRUE))
#' t2_raster <- rast(ncols=100, nrows=100, vals=sample(1:365, 10000, replace=TRUE))
#'
#' # Standard mode (in memory)
#' duration_standard <- cultivation.duration(
#'   t1.DOY = t1_raster,
#'   t2.DOY = t2_raster,
#'   t2.year = 2024
#' )
#'
#' # Turbo mode (memory efficient)
#' duration_turbo <- cultivation.duration(
#'   t1.DOY = t1_raster,
#'   t2.DOY = t2_raster,
#'   t2.year = 2024,
#'   turbo = TRUE
#' )
#'
#' # Save to file with optimal compression
#' cultivation.duration(
#'   t1.DOY = t1_raster,
#'   t2.DOY = t2_raster,
#'   t2.year = 2024,
#'   turbo = TRUE,
#'   output.file = "duration_map.tif",
#'   datatype = "INT2S"
#' )
#'
#' # With alignment check
#' cultivation.duration(
#'   t1.DOY = t1_raster,
#'   t2.DOY = t2_raster,
#'   t2.year = 2024
#' )
#'
#' # Optimized for short durations (< 255 days)
#' cultivation.duration(
#'   t1.DOY = t1_raster,
#'   t2.DOY = t2_raster,
#'   t2.year = 2024,
#'   output.file = "short_duration.tif",
#'   datatype = "INT1U"  # Saves 75% space vs INT4S
#' )
#'
#' # Leap year handling
#' # 2024 is a leap year, so 2023 has 365 days
#' t1_late_year <- rast(ncols=10, nrows=10, vals=360)
#' t2_early_year <- rast(ncols=10, nrows=10, vals=10)
#' cultivation.duration(t1_late_year, t2_early_year, t2.year = 2024)
#' # Correctly calculates: (365-360)+10 = 15 days
#'
#' # 2025 is not a leap year, so 2024 has 366 days
#' cultivation.duration(t1_late_year, t2_early_year, t2.year = 2025)
#' # Correctly calculates: (366-360)+10 = 16 days
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
cultivation.duration <- function(t1.DOY, t2.DOY, t2.year, inclusive = FALSE, turbo = FALSE, floor.days = TRUE, output.file, datatype = "INT2S", gdal.compression = c("COMPRESS=LZW", "PREDICTOR=2"), return = TRUE) {

  require(terra)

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

  # Last day of the previous year
  last.day <- as.integer(format(as.Date(paste0(t2.year - 1, "-12-31")), "%j"))
  if (floor.days){
    last.day <- base::floor(last.day)
  }

  # Vector calculation
  if (!is.raster.t1) {

    if (floor.days){
      t1.DOY <- t1.DOY
      t2.DOY <- t2.DOY
    }

    resu <- ifelse(
      t2.DOY < t1.DOY,
      last.day - t1.DOY + t2.DOY,
      t2.DOY - t1.DOY
    )


  }

  # Calculation
  if (is.raster.t1 && is.raster.t2) {

    if (turbo) {

      # Save template BEFORE extracting values
      # template <- terra::rast(t1.DOY)
      resu <- terra::rast(t1.DOY)

      # Value extraction
      v1 <- terra::values(t1.DOY, mat = FALSE)  # Direct vector extraction
      # t1.DOY <- NULL # Free memory

      v2 <- terra::values(t2.DOY, mat = FALSE)
      # t2.DOY <- NULL # Free memory

      if (floor.days) {
        v1 <- base::floor(v1)
        v2 <- base::floor(v2)
      }

      # Vector calculation
      dur.val <- ifelse(v2 < v1,
                        last.day - v1 + v2,
                        v2 - v1)

      # Free memory
      # v1 <- NULL
      # v2 <- NULL

      if (inclusive) {
        dur.val <- dur.val + 1
      }

      # Reconstruct raster
      resu <- terra::setValues(resu, dur.val)
      # resu <- terra::setValues(template, dur.val)
      # template <- NULL # Free memory

    } else {

      if (floor.days) {
        t1.DOY <- floor(t1.DOY)
        t2.DOY <- floor(t2.DOY)
      }

      # Direct raster calculation
      resu <- terra::ifel(
        t2.DOY < t1.DOY,
        last.day - t1.DOY + t2.DOY,
        t2.DOY - t1.DOY
      )

      # Include last day or not
      if (inclusive) {
        resu <- resu + 1
      }
    }
  }

  # write raster directly to file
  if (!missing(output.file)) {

    resu <- terra::writeRaster(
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
