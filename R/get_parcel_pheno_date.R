#' Extract an Observed Phenological Stage Date for a Parcel
#'
#' Summarises a phenology raster (values expected to be day-of-year) over
#' \code{v.parcel}, and optionally converts the resulting day-of-year to a
#' formatted calendar date.
#'
#' @param r.pheno A \code{SpatRaster} of phenological stage dates (as
#'   day-of-year), or a file path to one.
#' @param v.parcel A \code{SpatVector}, or a file path to one, representing
#'   the parcel to summarise over.
#' @param year Single numeric or \code{NULL}. Year used to convert the
#'   extracted day-of-year to a calendar date. Required if
#'   \code{date.to.format} is supplied.
#' @param date.to.format Character. If supplied, the output date format (as
#'   used by \code{\link[base]{format.Date}}) to convert the extracted
#'   day-of-year into via \code{\link{DOY.to.calendar}}. If missing, only the
#'   raw day-of-year is returned.
#' @param clip.method Character. Clipping method passed to
#'   \code{\link{parcel.raster.value}} (default \code{"mask"}).
#' @param clip.snap Character. Preferred snapping rule passed to
#'   \code{\link{parcel.raster.value}} (default \code{"in"}).
#' @param clip.touches Logical. If \code{TRUE} (default), cells touched by
#'   the parcel boundary are included in the mask.
#' @param raster.FUN Function used to summarise the clipped raster values
#'   (default \code{mean}).
#' @param raster.digits Integer. Decimal places to round the extracted
#'   day-of-year to (default \code{0}).
#' @param skip.crs Logical. If \code{FALSE} (default), stops with an error
#'   when \code{r.pheno} and \code{v.parcel} have different CRS.
#' @param verbose Logical. If \code{TRUE} (default), prints loading messages.
#'
#' @return
#'   If \code{date.to.format} is missing: the extracted day-of-year (numeric).
#'
#'   If \code{date.to.format} is supplied: a list with \code{DOY} (the
#'   extracted day-of-year) and \code{calendar.date} (formatted accordingly).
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
