#' Clip a Raster, Falling Back Across Snap Options if the Result is Empty
#'
#' @description
#' Wraps \code{SedConnectivity::r.clipper.single()} to clip \code{r} by
#' \code{clip.by}, retrying with alternative \code{snap} options
#' (\code{"near"}, \code{"in"}, \code{"out"}) whenever the requested option
#' produces an all-\code{NaN} raster (e.g. due to a slight extent/alignment
#' mismatch between \code{r} and \code{clip.by}).
#'
#' @param r A \code{SpatRaster} to clip.
#' @param clip.by A \code{SpatVector}, \code{SpatRaster}, or file path used as
#'   the clipping extent/mask.
#' @param method Character. Clipping method passed to
#'   \code{SedConnectivity::r.clipper.single()} (e.g. \code{"mask"} or
#'   \code{"extent"}).
#' @param snap Character. Preferred snapping rule (one of \code{"near"},
#'   \code{"in"}, \code{"out"}), tried first; the remaining options are tried
#'   in turn if it fails.
#' @param touches Logical. If \code{TRUE}, cells touched by the vector
#'   boundary are included in the mask.
#' @param return.result Logical. If \code{TRUE} (default), the clipped raster
#'   is returned.
#' @param skip.crs Logical. If \code{TRUE}, skips CRS alignment checks/reprojection.
#' @param verbose Logical. If \code{TRUE} (default), warns when a fallback
#'   \code{snap} option was needed, or when all options failed.
#'
#' @return
#'   A list with:
#'   \itemize{
#'     \item \code{raster}: the clipped \code{SpatRaster} (all-\code{NaN} if
#'       every \code{snap} option failed).
#'     \item \code{snap.used}: the \code{snap} option that produced the
#'       returned raster.
#'   }
#'
#' @seealso \code{\link[SedConnectivity]{r.clipper.single}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
clip.raster.with.fallback <- function(
    r,
    clip.by,
    method,
    snap,
    touches,
    return.result = TRUE,
    skip.crs,
    verbose = TRUE
) {

  snap.options <- c(snap, setdiff(c("near", "in", "out"), snap))

  for (snap.option in snap.options) {
    r.result <- SedConnectivity::r.clipper.single(
      r = r,
      clip.by       = clip.by,
      method        = method,
      snap          = snap.option,
      touches       = touches,
      return.result = return.result,
      skip.crs      = skip.crs,
      verbose      = FALSE
    )

    to.return <- list(
      "raster" = r.result,
      "snap.used" = snap.option
    )

    if (!all(is.nan(terra::values(to.return$raster)))) {
      if (snap.option != snap && verbose) {
        warning("Original snap='", snap, "' failed. Using snap='", snap.option, "'")
      }
      return(to.return)
    }
  }

  if (verbose) warning("All snap options failed. Returning all-NaN raster.")
  return(to.return)
}

