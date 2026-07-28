#' Summarise a Raster's Values Within a Parcel
#'
#' Clips \code{r.value} to \code{v.parcel} (via
#' \code{\link{clip.raster.with.fallback}}) and summarises the clipped cell
#' values with \code{FUN}.
#'
#' @param r.value A \code{SpatRaster}, or a file path to a raster file.
#' @param v.parcel A \code{SpatVector} representing the parcel to summarise
#'   over.
#' @param clip.method Character. Clipping method passed to
#'   \code{\link{clip.raster.with.fallback}} (default \code{"mask"}).
#' @param clip.snap Character. Preferred snapping rule passed to
#'   \code{\link{clip.raster.with.fallback}} (default \code{"in"}).
#' @param clip.touches Logical. If \code{TRUE} (default), cells touched by
#'   the parcel boundary are included in the mask.
#' @param FUN Function used to summarise the clipped raster values (default
#'   \code{mean}).
#' @param round.digits Integer. Decimal places to round the summary value to
#'   (default \code{0}).
#' @param skip.crs Logical. If \code{FALSE} (default), stops with an error
#'   when \code{r.value} and \code{v.parcel} have different CRS.
#' @param verbose Logical. If \code{TRUE} (default), prints loading messages
#'   and notes when a fallback \code{clip.snap} option was used.
#'
#' @return Single numeric value, the summarised raster value within the parcel.
#'
#' @seealso \code{\link{clip.raster.with.fallback}}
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
