#' Find, Load, and Cache a Reprojected Raster Matching a Reference CRS
#'
#' @description
#' Locates a raster file matching given patterns, either from a cache of
#' previously reprojected rasters (\code{save.dir}) or from a raw data
#' directory (\code{path.to.raw}), loads it, and reprojects it to match the
#' CRS of a reference object if needed. When reprojection occurs and
#' \code{save.dir} is provided, the reprojected raster is cached to disk for
#' reuse in subsequent calls, avoiding redundant reprojection.
#'
#' @details
#' The function proceeds as follows:
#' \enumerate{
#'   \item Determines the EPSG code of \code{ref}.
#'   \item If \code{save.dir} is provided, searches
#'     \code{file.path(save.dir, cache.subdir)} for a raster file already
#'     matching \code{patterns} and the EPSG code (i.e. a previously cached,
#'     correctly reprojected raster).
#'   \item If no cached file is found, searches \code{path.to.raw} for a raw
#'     raster file matching \code{patterns}.
#'   \item Loads the located raster and compares its CRS to \code{ref}.
#'   \item If the CRS differs, reprojects the raster via
#'     \code{\link[SedConnectivity]{r.reproject}}. If \code{save.dir} is
#'     \code{NULL}, the reprojection is performed on the fly and not saved.
#'     Otherwise, the reprojected raster is written to
#'     \code{file.path(save.dir, cache.subdir)} with the EPSG code appended
#'     to its file name, and reused on subsequent calls.
#' }
#'
#' @param patterns Character vector. Pattern(s) used to identify the target
#'   file, passed to \code{\link[CoveR]{find.my.file}}.
#' @param path.to.raw Character. Path to the directory containing the raw
#'   (non-reprojected) raster files.
#' @param file.format Character. File extension of the raster (e.g.
#'   \code{".tif"}), passed to \code{\link[CoveR]{find.my.file}}.
#' @param ref A \code{SpatVector} or \code{SpatRaster} used as the CRS
#'   reference for reprojection.
#' @param save.dir Character or \code{NULL}. Root directory used to look for
#'   and store cached reprojected rasters. If \code{NULL}, no caching is
#'   performed and reprojection (if needed) is done on the fly. Default is
#'   \code{NULL}.
#' @param cache.subdir Character. Subdirectory (relative to \code{save.dir})
#'   used to store and retrieve reprojected rasters. Default is
#'   \code{"Reprojected"}.
#' @param label Character. Optional label used in progress/status messages to
#'   identify the raster (e.g. the associated crop or variable name). Default
#'   is \code{""} (no label).
#' @param verbose Logical. If \code{TRUE}, prints high-level progress messages
#'   (file found, reprojection performed, etc.). Default is \code{TRUE}.
#' @param verbose.detailed Logical. If \code{TRUE}, prints detailed messages
#'   from \code{\link[CoveR]{find.my.file}} during file search. Default is
#'   \code{FALSE}.
#'
#' @return A \code{SpatRaster}, loaded from either the cached reprojected
#'   file or the raw file, and reprojected to match the CRS of \code{ref} if
#'   necessary.
#'
#' @seealso \code{\link[CoveR]{find.my.file}},
#'   \code{\link[SedConnectivity]{r.reproject}}
#'
#' @examples
#' \dontrun{
#' r <- get.or.cache.raster(
#'   patterns     = c("erosivity", "2022"),
#'   path.to.raw  = "path/to/raw/rasters",
#'   file.format  = ".tif",
#'   ref          = v.parcel,
#'   save.dir     = "path/to/cache",
#'   cache.subdir = "CoveR/Erosivity",
#'   label        = "erosivity",
#'   verbose      = TRUE
#' )
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
get.or.cache.raster <- function(
    patterns,
    path.to.raw,
    file.format,
    ref,
    epsg.code,
    save.dir           = NULL,
    cache.subdir       = "Reprojected",
    label              = "",
    verbose            = TRUE,
    verbose.detailed  = FALSE
) {

  path.raster <- NULL

  # Generate EPSG code
  if (missing(epsg.code)) {
    info      <- terra::crs(ref, describe = TRUE)
    epsg.code <- paste0(info$authority, info$code)
  }

  # ----- Look for an already reprojected file in save.dir -----
  if (!is.null(save.dir)) {

    existing.reprojected.file <- suppressMessages(
      CoveR::find.my.file(
        path      = file.path(save.dir, cache.subdir),
        patterns  = c(patterns, epsg.code),
        extension = file.format,
        verbose   = verbose.detailed
      )
    )

    if (!is.null(existing.reprojected.file)) {
      path.raster <- existing.reprojected.file

      if (verbose) {
        message("Already reprojected '", basename(path.raster), "' was found at 'save.dir' and will be used", if (nzchar(label)) paste0(" for '", label, "'"), ".")
      }
    }
  }

  # ----- If not found, look for the raw file -----
  if (is.null(path.raster)) {
    path.raster <- CoveR::find.my.file(
      path      = path.to.raw,
      patterns  = patterns,
      extension = file.format,
      verbose   = verbose.detailed
    )
  }

  # Load raster
  r <- terra::rast(path.raster)

  # ----- Verify CRS between ref and r -----
  if (!terra::same.crs(r, ref)) {

    if (is.null(save.dir)) {

      if (verbose) {
        message("The CRS of the reference vector and the raster", if (nzchar(label)) paste0(" ('", label, "')"), " don't match. Reprojecting on the fly (not saved).")
      }

      r <- suppressMessages(
        SedConnectivity::r.reproject(
          r             = r,
          crs.to        = ref,
          return.result = TRUE
        )
      )

    } else {

      if (verbose) {
        message("The CRS of the reference vector and the raster", if (nzchar(label)) paste0(" ('", label, "')"), " don't match. Reprojecting and saving.")
      }

      output.path <- file.path(save.dir, cache.subdir)
      dir.create(output.path, recursive = TRUE, showWarnings = FALSE)

      file.name <- tools::file_path_sans_ext(basename(path.raster))
      file.name <- paste0(file.name, "_", epsg.code, file.format)

      r <- suppressMessages(
        SedConnectivity::r.reproject(
          r             = r,
          crs.to        = ref,
          output.path   = output.path,
          file.name     = file.name,
          return.result = TRUE
        )
      )
    }
  }

  return(r)
}
