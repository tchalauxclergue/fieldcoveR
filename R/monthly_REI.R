#' Calculate monthly Rainfall Erosivity Index (REI)
#'
#' @description
#' Computes monthly Rainfall Erosivity Index (REI) rasters by normalizing monthly
#' R-factor values by annual totals. The REI represents the proportion of annual
#' erosivity occurring in each month (values 0-1). Supports memory-efficient
#' processing of large rasters using turbo mode.
#'
#' @param all.rasters List of 12 SpatRaster objects. Monthly R-factor rasters in
#'   chronological order (January to December). All rasters must have identical
#'   extent, resolution, and CRS.
#' @param year Integer. Year for labeling output rasters.
#' @param turbo Logical. If \code{TRUE}, uses memory-efficient vector-based
#'   processing (extracts values, calculates, then reconstructs rasters). If
#'   \code{FALSE}, uses direct raster operations via \code{terra::app()}.
#'   Recommended \code{TRUE} for large rasters.
#' @param round.val Logical. Whether to round REI values. Default: \code{TRUE}.
#' @param round.digits Integer. Number of decimal places for rounding.
#'   Default: \code{4}.
#' @param return.rasters Logical. If \code{TRUE}, returns list of REI rasters.
#'   If \code{FALSE}, only saves to disk (if \code{save.dir} specified).
#'   Default: \code{TRUE}.
#' @param return.annual Logical. If \code{TRUE}, includes annual R-factor raster
#'   in returned list and saves it to disk. Default: \code{FALSE}.
#' @param save.dir Character string. Directory path for saving output rasters.
#'   Directory must exist. If missing, rasters are not saved to disk.
#' @param note Character string. Optional suffix added to output filenames
#'   (e.g., \code{"_scenario1"}).
#' @param datatype Character string. GDAL datatype for output rasters. Default:
#'   \code{"FLT4S"} (32-bit float). Use \code{"FLT8S"} for higher precision.
#' @param gdal.compression Character vector. GDAL compression options. Default:
#'   \code{c("COMPRESS=LZW", "PREDICTOR=3", "TILED=YES")} optimized for
#'   floating-point data.
#' @param overwrite Logical. Whether to overwrite existing files. Default: \code{TRUE}.
#' @param skip.verif Logical. If \code{TRUE}, skips input validation checks
#'   (faster but risky). Default: \code{FALSE}.
#'
#' @return
#' If \code{return.rasters = TRUE}, returns a named list of SpatRaster objects:
#' \itemize{
#'   \item \code{REI_YYYY_Jan} through \code{REI_YYYY_Dec}: Monthly REI rasters
#'     with values 0-1 (or \code{NA} where annual R-factor is zero)
#'   \item \code{Rfactor}: Annual R-factor raster (only if \code{return.annual = TRUE})
#' }
#' If \code{return.rasters = FALSE}, returns \code{NULL} (rasters only saved to disk).
#'
#' @details
#' \strong{REI Calculation:}
#'
#' For each month \emph{i}:
#' \deqn{REI_i = \frac{R_{factor,i}}{\sum_{j=1}^{12} R_{factor,j}}}
#'
#' where \eqn{R_{factor,i}} is the monthly rainfall erosivity.
#'
#' \strong{Processing Modes:}
#' \describe{
#'   \item{\strong{Standard mode (\code{turbo = FALSE})}}{
#'     Uses \code{terra::app()} for raster operations. Suitable for small to
#'     moderate rasters. Memory usage scales with raster size.
#'   }
#'   \item{\strong{Turbo mode (\code{turbo = TRUE})}}{
#'     Extracts raster values to vectors, performs calculations in memory,
#'     then reconstructs rasters. ~50-70\% memory reduction for large rasters.
#'     Includes explicit garbage collection (\code{gc()}) to free memory.
#'   }
#' }
#'
#' \strong{Special Cases:}
#' \itemize{
#'   \item Pixels with annual R-factor = 0 are set to \code{NA} (avoids division by zero)
#'   \item Infinite values (e.g., from 0/0) are converted to \code{NA}
#' }
#'
#' \strong{Output Files (if \code{save.dir} provided):}
#' \itemize{
#'   \item Monthly: \code{REI_YYYY-M[_note].tiff} (M = 1-12)
#'   \item Annual: \code{Rfactor_YYYY[_note].tiff} (if \code{return.annual = TRUE})
#' }
#'
#' @examples
#' \dontrun{
#' # Load monthly R-factor rasters
#' rfactor_files <- list.files("path/to/rfactor", pattern = "*.tif$", full.names = TRUE)
#' monthly_rfactor <- lapply(rfactor_files, terra::rast)
#'
#' # Calculate REI (turbo mode)
#' rei_list <- monthly.REI(
#'   all.rasters = monthly_rfactor,
#'   year = 2024,
#'   turbo = TRUE,
#'   return.annual = TRUE,
#'   save.dir = "output/REI",
#'   note = "baseline"
#' )
#'
#' # Access monthly REI
#' january_rei <- rei_list$REI_2024_Jan
#' annual_rfactor <- rei_list$Rfactor
#'
#' # Plot July REI (peak erosivity month)
#' terra::plot(rei_list$REI_2024_Jul, main = "July REI 2024")
#'
#' # Save only (no return)
#' monthly.REI(
#'   all.rasters = monthly_rfactor,
#'   year = 2024,
#'   turbo = TRUE,
#'   return.rasters = FALSE,
#'   save.dir = "output/REI"
#' )
#' }
#'
#' @seealso
#' \code{\link[terra]{app}} for raster calculations,
#' \code{\link[terra]{writeRaster}} for saving rasters
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
monthly.REI <- function(
    all.rasters,
    year,
    turbo,
    round.val = TRUE,
    round.digits = 4,
    return.rasters = TRUE,
    return.annual = FALSE,
    save.dir,
    note,
    datatype = "FLT4S",
    gdal.compression = c("COMPRESS=LZW", "PREDICTOR=3", "TILED=YES"),
    r.na = NaN,
    overwrite = TRUE,
    skip.verif = FALSE
) {

  require(terra)

  # Validations
  if (!skip.verif) {

    # File validation
    if (length(all.rasters) != 12) {
      stop(sprintf("A total of 12 rasters is expected for a year, 'all.rasters' has %s.", length(all.rasters)))
    }

    if (!all(sapply(all.rasters, inherits, "SpatRaster"))) {
      stop("All elements of 'all.rasters' must be SpatRaster (see terra::rast).")
    }

    # Raster alignment validation
    ref.ext <- terra::ext(all.rasters[[1]])
    ref.res <- terra::res(all.rasters[[1]])
    ref.crs <- terra::crs(all.rasters[[1]])

    for (i in 2:length(all.rasters)) {
      if (!identical(terra::ext(all.rasters[[i]]), ref.ext) ||
          !identical(terra::res(all.rasters[[i]]), ref.res) ||
          terra::crs(all.rasters[[i]]) != ref.crs) {
        stop("All rasters must have the same extend, resolution and CRS. Please verify using terra ext, res, crs functions.")
      }
    }

    # Check saving location
    if (!missing(save.dir) && !dir.exists(save.dir)) {
      stop("The file path '", save.dir, "' does not exist.")
    }
  }

  # Calculation
  if (turbo) {

    # Save template BEFORE extracting values
    template <- terra::rast(all.rasters[[1]])

    vals <- list()

    # Direct vector extraction
    vals <- lapply(all.rasters, function(r) {
      terra::values(r, mat = FALSE)
    })
    # Free memory
    all.rasters <- NULL
    gc(verbose = FALSE)


    # Annual erosivity
    annual <- Reduce('+', vals)
    annual[annual == 0] <- NA # avoid division with zero

    # REI calculation
    REI.vals <- lapply(vals, function(v) {
      rei <- v / annual
      rei[is.infinite(rei)] <- NA  # Gestion Inf
      if (round.val) {rei <- base::round(rei, digits = round.digits)}
      return(rei)
    })
    # Free memory
    vals <- NULL
    if (!return.annual) {annual <- NULL}
    gc(verbose = FALSE)


    # Reconstruct raster
    REI.raster <- lapply(REI.vals, function(v) {
      terra::setValues(template, v)
    })

    if (return.annual) {
      Rfactor.annual <- terra::setValues(template, annual)
      annual <- NULL
    }
    # Free memory
    template <- NULL
    REI.vals <- NULL
    gc(verbose = FALSE)

  } else {
    # DEFAULT - Direct raster calculation

    # Annual erosivity
    Rfactor.annual <- terra::app(
      terra::rast(all.rasters),
      fun = function(x) {
        # Somme en ignorant les NA
        rowSums(x, na.rm = TRUE)
      }
    )
    Rfactor.annual <- terra::ifel(Rfactor.annual == 0, r.na, Rfactor.annual) # avoid division with zero


    # REI calculation
    REI.raster <- lapply(seq_along(all.rasters), function(i) {
      rei <- all.rasters[[i]] / Rfactor.annual

      if (round.val) {
        rei <- terra::round(rei, digits = round.digits)
      }

      return(rei)
    })

    # Free memory
    if (!return.annual) {Rfactor.annual <- NULL}
  }

  # Rasters labelling
  month.names <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  names(REI.raster) <- paste(month.names[1:length(REI.raster)], year, sep = "_")

  # write raster directly to file
  if (!missing(save.dir)) {
    for (i in seq_along(REI.raster)) {
      filename <- paste0("REI_", year, "-", i)
      if (!missing(note)) {
        filename <- paste0(filename, "_", note)
      }

      filepath <- paste0(save.dir, "/", filename, ".tiff")

      terra::writeRaster(
        x = REI.raster[[i]],
        filename = filepath,
        overwrite = overwrite,
        datatype = datatype,
        gdal = gdal.compression
      )
    }

    if (return.annual) {

      filename <- paste0("Rfactor_", year)
      if (!missing(note)) {
        filename <- paste0(filename, "_", note)
      }

      filepath <- paste0(save.dir, "/", filename, ".tiff")

      terra::writeRaster(
        x = Rfactor.annual,
        filename = filepath,
        overwrite = overwrite,
        datatype = datatype,
        gdal = gdal.compression
      )

    }
  }
  if (return.rasters) {
    if (return.annual) {
      Rfac.name <- paste("Rfactor", year, sep = "_")
      REI.raster[[Rfac.name]] <- Rfactor.annual
    }
    return(REI.raster)
  }
}
