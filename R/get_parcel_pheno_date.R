#' Extract a phenological DOY value for a field polygon and convert it to a calendar date
#'
#' Extracts a summary phenological stage value (as day-of-year, DOY) from a
#' phenology raster over a field polygon, and optionally converts it to a
#' calendar date.
#'
#' @param r.pheno A \code{SpatRaster} of phenological DOY values, or a file
#'   path to a raster file.
#' @param v.parcel A \code{SpatVector} representing the field polygon, or a
#'   file path to a vector file. Must share the same CRS as \code{r.pheno}
#'   (no automatic reprojection is performed; reproject inputs beforehand
#'   if needed, e.g. with \code{SedConnectivity::r.reproject}).
#' @param year Integer. Year associated with the phenology raster, used for
#'   DOY-to-date conversion.
#' @param date.to.format Character. Target date format (e.g. \code{"\%d-\%b"})
#'   passed to \code{CoveR::DOY.to.calendar}. If missing, only the DOY value
#'   is returned.
#' @param clip.method Character. Clipping method passed to
#'   \code{CoveR::parcel.raster.value}. Default is \code{"mask"}.
#' @param clip.snap Character. Snapping rule passed to
#'   \code{CoveR::parcel.raster.value}. Default is \code{"in"}.
#' @param clip.touches Logical. If \code{TRUE}, cells touched by the polygon
#'   boundary are included. Default is \code{TRUE}.
#' @param raster.FUN Function. Summary function applied over the clipped
#'   raster (e.g. \code{mean}). Default is \code{mean}.
#' @param raster.digits Integer. Number of decimal digits to round the
#'   extracted DOY value. Default is \code{0}.
#' @param verbose Logical. If \code{TRUE}, progress messages are printed.
#'   Default is \code{TRUE}.
#'
#' @return If \code{date.to.format} is missing, a single numeric DOY value.
#'   Otherwise, a list with:
#'   \describe{
#'     \item{DOY}{The extracted phenological DOY value.}
#'     \item{Year}{The year used for the DOY-to-date conversion.}
#'     \item{Calendar}{The corresponding calendar date, formatted according
#'       to \code{date.to.format}.}
#'   }
#'
#' @seealso \code{\link{parcel.raster.value}}, \code{\link{DOY.to.calendar}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
get.parcel.pheno.date <- function(
    r.pheno,
    v.parcel,
    year          = NULL,
    date.to.format,
    clip.method   = "mask",
    clip.snap     = "in",
    clip.touches  = TRUE,
    raster.FUN    = mean,
    raster.digits = 0,
    skip.crs      = FALSE,
    verbose       = TRUE
){

  # ----- Input validation -----

  if (is.character(r.pheno)) {
    if (!file.exists(r.pheno)) {
      stop("The file path provided for `r.pheno` does not exist: ", r.pheno)
    }
    if (verbose) message("Loading `r.pheno` from path: ", r.pheno)
    r.pheno <- terra::rast(r.pheno)

  } else if (!inherits(r.pheno, "SpatRaster")) {
    stop(
      "`r.pheno` must be either:\n",
      "  - a SpatRaster object, or\n",
      "  - a valid file path (character string) to a raster file."
    )
  }

  if (is.character(v.parcel)) {
    if (!file.exists(v.parcel)) {
      stop("The file path provided for `v.parcel` does not exist: ", v.parcel)
    }
    if (verbose) message("Loading `v.parcel` from path: ", v.parcel)
    v.parcel <- terra::vect(v.parcel)

  } else if (!inherits(v.parcel, "SpatVector")) {
    stop(
      "`v.parcel` must be either:\n",
      "  - a SpatVector object, or\n",
      "  - a valid file path (character string) to a raster file."
    )
  }

  # ---- CRS CHECK / REPROJECTION ----
  if (!skip.crs) {
    if (!terra::same.crs(r.pheno, v.parcel)) {
      stop(
        "CRS mismatch:\n",
        "  Raster : ", terra::crs(r.pheno,  proj = TRUE), "\n",
        "  Vector : ", terra::crs(v.parcel, proj = TRUE), "\n",
        "Reproject one input before clipping (see SedConnectivity::r.reproject)."
      )
    }
  }

  # ----- Extract v.parcel value from r.pheno -----

  dates <- CoveR::parcel.raster.value(
    r.value      = r.pheno,
    v.parcel     = v.parcel,
    clip.method  = clip.method,
    clip.snap    = clip.snap,
    clip.touches = clip.touches,
    FUN          = raster.FUN,
    round.digits = raster.digits,
    skip.crs     = skip.crs,
    verbose      = verbose
  )

  # ----- Convert DOY to calendar date -----



  if (!missing(date.to.format)) {

    calendar.date <- CoveR::DOY.to.calendar(
      date      = dates,
      year      = year,
      to.format = date.to.format
    )

    to.return <- list(
      "DOY"      = dates,
      "calendar.date" = calendar.date
    )
  } else {
    to.return <- dates
  }

  return(to.return)
}
