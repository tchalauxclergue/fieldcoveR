# In-memory cache of rasters resolved by get.or.cache.raster(), for the
# lifetime of the current R session (internal, not exported).
.fieldcoveR.raster.cache <- new.env(parent = emptyenv())

#' Load a raster, reprojecting and caching it if needed
#'
#' Finds a raster file matching \code{patterns} under \code{path.to.raw} and
#' loads it, reusing a previously-reprojected copy from
#' \code{save.dir/cache.subdir} if one exists. If the raster's CRS does not
#' match \code{ref}, it is reprojected on the fly (and cached to
#' \code{save.dir/cache.subdir} for future calls, if \code{save.dir} is
#' supplied).
#'
#' @param patterns Character vector of patterns identifying the raw raster
#'   file, passed to \code{\link{find.my.file}}.
#' @param path.to.raw Character. Directory containing the raw raster files.
#' @param file.format Character. Raster file extension (e.g. \code{".tif"}).
#' @param ref A spatial object (e.g. \code{SpatVector}) whose CRS the raster
#'   must match.
#' @param epsg.code Character. EPSG code (e.g. \code{"EPSG:25832"}) used to
#'   name/find the cached reprojected file. If missing, derived from
#'   \code{ref}'s CRS.
#' @param save.dir Character or \code{NULL}. Directory under which
#'   reprojected rasters are cached (and looked up first). If \code{NULL},
#'   no caching is used and reprojection (if needed) happens on the fly only.
#' @param cache.subdir Character. Sub-directory of \code{save.dir} used for
#'   this raster's cache (default \code{"Reprojected"}).
#' @param label Character. Optional label used only in progress messages
#'   (default \code{""}).
#' @param verbose Logical. If \code{TRUE} (default), prints messages about
#'   cache hits and reprojection.
#' @param verbose.detailed Logical. If \code{TRUE}, passes verbose output to
#'   \code{\link{find.my.file}} (default \code{FALSE}).
#' @param use.memory.cache Logical. If \code{TRUE} (default), keeps an
#'   in-memory cache (for the current R session) of rasters already loaded,
#'   keyed by \code{patterns}/\code{path.to.raw}/\code{epsg.code}/
#'   \code{save.dir}. Repeated calls for the same raster (e.g. the same crop's
#'   phenology raster, requested for many fields) are then served from memory
#'   instead of re-doing file lookup, loading and CRS reprojection each time.
#'
#' @return A \code{SpatRaster}, in the CRS of \code{ref}.
#'
#' @seealso \code{\link{find.my.file}}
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
    verbose.detailed  = FALSE,
    use.memory.cache   = TRUE
) {

  path.raster <- NULL

  # Generate EPSG code
  if (missing(epsg.code)) {
    info      <- terra::crs(ref, describe = TRUE)
    epsg.code <- paste0(info$authority, info$code)
  }

  # ----- In-memory cache: skip file lookup/loading/reprojection entirely
  # ----- if this exact raster was already resolved earlier this session -----
  if (use.memory.cache) {
    cache.key <- paste(
      paste(patterns, collapse = "|"), file.format, epsg.code,
      path.to.raw, save.dir, cache.subdir,
      sep = "::"
    )

    if (exists(cache.key, envir = .fieldcoveR.raster.cache, inherits = FALSE)) {
      if (verbose.detailed) {
        message("Using in-memory cached raster", if (nzchar(label)) paste0(" for '", label, "'"), ".")
      }
      return(get(cache.key, envir = .fieldcoveR.raster.cache, inherits = FALSE))
    }
  }

  # ----- Look for an already reprojected file in save.dir -----
  if (!is.null(save.dir)) {

    existing.reprojected.file <- suppressMessages(
      fieldcoveR::find.my.file(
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
    path.raster <- fieldcoveR::find.my.file(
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
        fieldcoveR::r.reproject(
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
        fieldcoveR::r.reproject(
          r             = r,
          crs.to        = ref,
          output.path   = output.path,
          file.name     = file.name,
          return.result = TRUE
        )
      )
    }
  }

  if (use.memory.cache) {
    assign(cache.key, r, envir = .fieldcoveR.raster.cache)
  }

  return(r)
}
