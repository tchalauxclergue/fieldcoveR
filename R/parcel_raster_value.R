#' Extract a summary value from a raster for a single field polygon
#'
#' Clips a raster to a field polygon (reprojecting automatically if needed)
#' and computes a summary statistic (e.g. mean) over the clipped cells.
#'
#' @param r A \code{SpatRaster} or a file path to a raster file.
#' @param v.parcel A \code{SpatVector} representing the field polygon.
#' @param clip.method Character. Clipping method passed to
#'   \code{SedConnectivity::r.clipper.single}. Default is \code{"mask"}.
#' @param clip.snap Character. Snapping rule passed to
#'   \code{SedConnectivity::r.clipper.single}. Default is \code{"in"}.
#' @param clip.touches Logical. If \code{TRUE}, cells touched by the polygon
#'   boundary are included. Default is \code{TRUE}.
#' @param FUN Character. Summary function name passed to \code{terra::global}
#'   (e.g. \code{mean}, \code{sum}, etc). Default is \code{mean}.
#' @param round.digits Integer. Number of decimal digits to round the result.
#'   Default is \code{0}.
#' @param verbose Logical. If \code{TRUE}, progress messages are printed.
#'   Default is \code{TRUE}.
#'
#' @return A single numeric value: the summary statistic of the raster over
#'   the field polygon.
#'
#' @importFrom terra rast same.crs crs global
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
parcel.raster.value <- function(
    r.value,
    v.parcel,
    clip.method      = "mask",
    clip.snap        = "in",
    clip.touches     = TRUE,
    FUN              = mean,
    round.digits     = 0,
    skip.crs         = FALSE,
    verbose          = TRUE
) {

  # ---- LOAD RASTER ----
  if (is.character(r.value)) {
    if (!file.exists(r.value)) {
      stop("The file path provided for `r.value` does not exist: ", r.value)
    }
    if (verbose) message("Loading `r.value` from path: ", r.value)
    r.value <- terra::rast(r.value)

  } else if (!inherits(r.value, "SpatRaster")) {
    stop(
      "`r.value` must be either:\n",
      "  - a SpatRaster object, or\n",
      "  - a valid file path (character string) to a raster file."
    )
  }

  # ---- CRS CHECK / REPROJECTION ----
  if (!skip.crs) {
    if (!terra::same.crs(r.value, v.parcel)) {
      stop(
        "CRS mismatch:\n",
        "  Raster : ", terra::crs(r.value,  proj = TRUE), "\n",
        "  Vector : ", terra::crs(v.parcel, proj = TRUE), "\n",
        "Reproject one input before clipping (see SedConnectivity::r.reproject)."
      )
    }
  }

  # ---- CLIP ----
  clip.result <- CoveR::clip.raster.with.fallback(
    r              = r.value,
    clip.by        = v.parcel,
    method         = clip.method,
    snap           = clip.snap,
    touches        = clip.touches,
    return.result  = TRUE,
    skip.crs       = skip.crs,
    verbose        = verbose
  )

  r.parcel <- clip.result$raster

  # Log which snap parameter was used (for reproducibility)
  if (verbose && clip.result$snap.used != clip.snap) {
    message("Note: snap parameter adjusted from '", clip.snap, "' to '", clip.result$snap.used, "'")
  }

  # ---- SUMMARY VALUE ----
  parcel.value <- terra::global(r.parcel, fun = FUN, na.rm = TRUE)[[1]]
  parcel.value <- round(parcel.value, digits = round.digits)

  # ---- RETURN ----
  return(parcel.value)
}
