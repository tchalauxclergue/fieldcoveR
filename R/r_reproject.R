#' Reproject a single raster to a new coordinate reference system
#'
#' Reprojects a \code{SpatRaster} to a new coordinate reference system (CRS),
#' optionally aligning it to a reference raster grid (resolution/origin) and
#' resampling using a specified method.
#'
#' @param r A \code{SpatRaster} object to reproject, or a file path to a
#'   raster file.
#' @param crs.to Character, numeric (EPSG code), or \code{SpatRaster}/file
#'   path. The target coordinate reference system. If a \code{SpatRaster} or
#'   raster file path is supplied, its CRS (and optionally its grid, see
#'   \code{align.to.template}) will be used.
#' @param method Character. Resampling method passed to
#'   \code{terra::project}. Common choices are \code{"bilinear"} (continuous
#'   data) or \code{"near"} (categorical data). Default is \code{"bilinear"}.
#' @param res Numeric or \code{NULL}. Target resolution (single value or
#'   vector of length 2, in target CRS units). If \code{NULL}, resolution is
#'   determined automatically by \code{terra::project}. Ignored if
#'   \code{align.to.template = TRUE}. Default is \code{NULL}.
#' @param align.to.template Logical. If \code{TRUE} and \code{crs.to} is a
#'   \code{SpatRaster} (or path to one), the output raster is aligned to the
#'   template's grid (resolution, origin, extent behaviour) using
#'   \code{terra::project} with \code{y = template}. Default is \code{FALSE}.
#' @param threads Logical. If \code{TRUE}, enables multi-threaded processing
#'   in \code{terra::project}. Default is \code{FALSE}.
#' @param output.path Character. Path to the directory where output raster
#'   will be saved. If omitted, no file is written to disk.
#' @param file.name Character or \code{NULL}. An optional file name base.
#'   If omitted, a default file name will be used.
#' @param overwrite Logical. If \code{TRUE}, existing files at the output path
#'   are overwritten. Default is \code{TRUE}.
#' @param r.datatype Character. GDAL data type for output raster files.
#'   Default is \code{"FLT4S"}.
#' @param r.gdal.compression Character vector. GDAL creation options for
#'   compression. Default is \code{c("COMPRESS=LZW", "PREDICTOR=2")}.
#' @param return.result Logical. If \code{TRUE}, the reprojected
#'   \code{SpatRaster} is returned. Default is \code{TRUE}.
#' @param verbose Logical. If \code{TRUE}, progress messages are printed to
#'   the console. Default is \code{TRUE}.
#'
#' @return A \code{SpatRaster} if \code{return.result = TRUE}, otherwise
#'   \code{NULL} invisibly.
#'
#' @importFrom terra rast vect project crs same.crs writeRaster tmpFiles
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
r.reproject <- function(
    r,
    crs.to,
    method             = "bilinear",
    res                = NULL,
    align.to.template  = FALSE,
    threads            = FALSE,
    output.path,
    file.name,
    overwrite          = TRUE,
    r.datatype         = "FLT4S",
    r.gdal.compression = c("COMPRESS=LZW", "PREDICTOR=2"),
    verbose            = TRUE,
    return.result      = TRUE
) {

  # ---- LOAD RASTER ----
  if (is.character(r)) {
    if (verbose) cat("Loading 'r': ", basename(r), "\n")

    ext <- tolower(tools::file_ext(r))

    if (ext %in% c("tif", "tiff", "img", "nc", "grd")) {
      r <- terra::rast(r)
    } else {
      stop("Unrecognized file format for 'r': ", r)
    }
  }

  # ---- LOAD / RESOLVE TARGET CRS ----
  is.template <- FALSE

  if (is.character(crs.to) && length(crs.to) == 1 && file.exists(crs.to)) {

    if (verbose) cat("Loading CRS template: ", basename(crs.to), "\n")

    ext <- tolower(tools::file_ext(crs.to))

    if (ext %in% c("tif", "tiff", "img", "nc", "grd")) {
      crs.to <- terra::rast(crs.to)
      is.template <- TRUE
    } else if (ext %in% c("shp", "gpkg", "geojson", "kml")) {
      crs.to <- terra::vect(crs.to)
    } else {
      stop("Unrecognized file format for 'crs.to': ", ext)
    }
  }

  if (inherits(crs.to, "SpatRaster")) {
    is.template <- TRUE
  }

  # ---- CRS ALREADY MATCHING? ----
  target.crs <- if (is.template || inherits(crs.to, "SpatVector")) {
    terra::crs(crs.to)
  } else {
    terra::crs(crs.to, proj = TRUE) |> suppressWarnings()
  }

  if (terra::same.crs(r, if (is.template || inherits(crs.to, "SpatVector")) crs.to else target.crs)) {
    if (verbose) cat("  Note: 'r' already in target CRS. No reprojection needed, but processing continues (e.g. for realignment).\n")
  }

  # ---- OUTPUT PATH ----
  if (!missing(output.path)) {

    if (missing(file.name)) {
      file.name <- "Reprojected"
    }

    full.path <- file.path(output.path, file.name)

    if (file.exists(full.path) && !overwrite) {
      if (verbose) cat("  Skip - File exists and overwrite = FALSE: ", full.path, "\n")
      return(invisible(NULL))
    }
  }

  # ---- REPROJECTION ----
  if (verbose) cat("  Reprojecting raster...\n")

  if (align.to.template && is.template) {

    if (verbose) cat("  - Aligning to template grid...\n")

    result <- terra::project(
      x       = r,
      y       = crs.to,
      method  = method,
      threads = threads
    )

  } else {

    proj.args <- list(
      x       = r,
      y       = target.crs,
      method  = method,
      threads = threads
    )

    if (!is.null(res)) {
      proj.args$res <- res
    }

    result <- do.call(terra::project, proj.args)
  }

  if (verbose) cat("> Reprojected\n")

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
    terra::tmpFiles(remove = TRUE)
    return(invisible(NULL))
  }

  return(result)
}
