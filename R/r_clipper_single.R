#' Clip a single raster to a spatial extent or mask
#'
#' Crops and optionally masks a \code{SpatRaster} using a single vector or
#' raster object. This function is the core clipping engine called by
#' \code{r.clipper}. It can also be used directly for single clipping
#' operations.
#'
#' @param r A \code{SpatRaster} object to clip.
#' @param clip.by A \code{SpatVector}, \code{SpatRaster}, or file path to a
#'   vector or raster file used to define the clipping extent or mask.
#' @param method Character. Clipping method. \code{"mask"} crops and masks the
#'   raster to the shape of \code{clip.by}. \code{"extent"} crops to the
#'   bounding box only. Default is \code{"mask"}.
#' @param snap Character. Snapping rule for extent alignment during crop.
#'   Passed to \code{terra::crop}. Default is \code{"near"}.
#' @param touches Logical. If \code{TRUE}, cells touched by the vector boundary
#'   are included in the mask. Only applies when \code{clip.by} is a
#'   \code{SpatVector}. Default is \code{FALSE}.
#' @param inverse Logical. If \code{TRUE}, the mask is inverted: cells
#'   \emph{inside} \code{clip.by} are set to \code{updatevalue}. Default is
#'   \code{FALSE}.
#' @param updatevalue Numeric. Value assigned to masked cells. Default is
#'   \code{NaN}.
#' @param align.to.clip Logical. If \code{TRUE} and \code{clip.by} is a
#'   \code{SpatRaster}, resamples \code{r} to the grid of \code{clip.by}
#'   before masking. Default is \code{FALSE}.
#' @param output.path Character. Path to the directory where output rasters
#'   will be saved. If omitted, no files are written to disk.
#' @param file.name Character or \code{NULL}. An optional full output file
#'   name, including its extension. If omitted, a default file name will be
#'   used.
#' @param overwrite Logical. If \code{TRUE}, existing files at the output path
#'   are overwritten. Default is \code{TRUE}.
#' @param r.datatype Character. GDAL data type for output raster files.
#'   Default is \code{"FLT4S"}.
#' @param r.gdal.compression Character vector. GDAL creation options for
#'   compression. Default is \code{c("COMPRESS=LZW", "PREDICTOR=2")}.
#' @param skip.crs Logical. If \code{TRUE}, the check that \code{r} and
#'   \code{clip.by} share the same CRS is skipped. Default is \code{FALSE}.
#' @param return.result Logical. If \code{TRUE}, the clipped
#'   \code{SpatRaster} is returned. Default is \code{TRUE}.
#' @param verbose Logical. If \code{TRUE}, progress messages are printed to
#'   the console. Default is \code{TRUE}.
#'
#' @return A \code{SpatRaster} if \code{return.result = TRUE}, otherwise
#'   \code{NULL} invisibly.
#'
#' @seealso \code{\link{r.clipper}}
#'
#' @importFrom terra rast vect crop mask resample same.crs crs writeRaster tmpFiles
#'
#' @author Thomas Chalaux-Clergue
#'
#' @keywords internal
#'
#' @export
r.clipper.single <- function(
    r,
    clip.by,
    method             = "mask",
    snap               = "near",
    touches            = FALSE,
    inverse            = FALSE,
    updatevalue        = NaN,
    align.to.clip      = FALSE,
    output.path,
    file.name,
    overwrite          = TRUE,
    r.datatype         = "FLT4S",
    r.gdal.compression = c("COMPRESS=LZW", "PREDICTOR=2"),
    skip.crs           = FALSE,
    verbose            = TRUE,
    return.result      = TRUE
) {

  # ---- LOAD CLIP VECTOR ----
  if (is.character(r)) {
    if (verbose) cat("Loading 'r': ", basename(r), "\n")

    ext <- tolower(tools::file_ext(r))

    if (ext %in% c("shp", "gpkg", "geojson", "kml")) {
      r <- terra::vect(r)
    } else if (ext %in% c("tif", "tiff", "img", "nc", "grd")) {
      r <- terra::rast(r)
    } else {
      stop("Unrecognized file format for 'r': ", r)
    }
  }

  if (is.character(clip.by)) {
    if (verbose) cat("Loading clip object: ", basename(clip.by), "\n")

    ext <- tolower(tools::file_ext(clip.by))

    if (ext %in% c("shp", "gpkg", "geojson", "kml")) {
      clip.by <- terra::vect(clip.by)
    } else if (ext %in% c("tif", "tiff", "img", "nc", "grd")) {
      clip.by <- terra::rast(clip.by)
    } else {
      stop("Unrecognized file format for 'clip.by': ", ext)
    }
  }

  # Determine clip type
  is.raster.clip <- inherits(clip.by, "SpatRaster")
  is.vector.clip <- inherits(clip.by, "SpatVector")

  if (!is.raster.clip && !is.vector.clip) {
    stop("'clip.by' must be a SpatRaster, SpatVector, or path to raster/vector file")
  }

  # ---- CRS CHECK ----
  if (!skip.crs) {
    if (!terra::same.crs(r, clip.by)) {
      stop(
        "CRS mismatch:\n",
        "  Raster : ", terra::crs(r,       proj = TRUE), "\n",
        "  Vector : ", terra::crs(clip.by, proj = TRUE), "\n",
        "Reproject one input before clipping."
      )
    }
  }
  # ---- OUTPUT PATH ----
  if (!missing(output.path)) {

    if (missing(file.name)) {
      file.name <- "Clipped"
    }

    full.path <- file.path(output.path, file.name)

    if (file.exists(full.path) && !overwrite) {
      if (verbose) cat("  Skip - File exists and overwrite = FALSE: ", full.path, "\n")
      return(invisible(NULL))
    }
  }

  # ---- CLIPPING ----

  if (verbose) { cat("  Cropping to extent...\n") }

  result <- terra::crop(
    x = r,
    y = clip.by,
    snap = snap
  )

  if (verbose) { cat("> Clipped\n") }


  if (method == "mask") {

    if (is.raster.clip) {

      if (align.to.clip) {

        if (verbose) { cat("  - Aligning grids...\n") }
        result <- terra::resample(result, clip.by, method = "near")
      }

      if (verbose) { cat("  Masking by raster boundary...\n") }

      result <- terra::mask(
        x           = result,
        mask        = clip.by,
        inverse     = inverse,
        updatevalue = updatevalue
      )
    }

    if (is.vector.clip) {

      if (verbose) { cat("  Masking by vector boundary...\n") }

      result <- terra::mask(
        x           = result,
        mask        = clip.by,
        inverse     = inverse,
        updatevalue = updatevalue,
        touches     = touches
      )
    }

    if (verbose) { cat("> Masked\n") }
  }


  # ---------- SAVING ----------
  if (!missing(output.path)) {

    if (verbose) cat("  Writing:", full.path, "\n")

    terra::writeRaster(
      x         = result,
      filename  = full.path,
      overwrite = overwrite,
      datatype  = r.datatype,
      gdal      = r.gdal.compression
    )
  }

  # ---------- RETURN ----------
  if (!return.result) {
    rm(result)
    terra::tmpFiles(remove = TRUE)   # Purge any terra temp files created during processing
    return(invisible(NULL))
  }

  return(result)
}
