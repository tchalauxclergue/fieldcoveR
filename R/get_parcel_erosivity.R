#' Extract period-wise rainfall erosivity values for a parcel
#'
#' Given one raster per period of \code{year} at the requested
#' \code{resolution}, summarises each raster over \code{v.parcel} to obtain a
#' named vector of period-wise erosivity values.
#'
#' @param r.erosivity A \code{SpatRaster} (single- or multi-layer), a
#'   character vector of raster file paths, or a list of \code{SpatRaster}
#'   objects. Must contain exactly one layer per period of \code{resolution}
#'   in \code{year}, in chronological order.
#' @param v.parcel A \code{SpatVector}, or a file path to one, representing
#'   the parcel to summarise over.
#' @param year Single numeric. Year the rasters in \code{r.erosivity} span.
#' @param resolution Character. Temporal resolution of \code{r.erosivity},
#'   one of \code{"day"}, \code{"week"}, \code{"2-week"}, \code{"month"},
#'   \code{"2-month"}, \code{"3-month"}, \code{"4-month"}, \code{"6-month"},
#'   or \code{"year"}. Matched via \code{match.arg()}.
#' @param clip.method Character. Clipping method passed to
#'   \code{\link{parcel.raster.value}} (default \code{"mask"}).
#' @param clip.snap Character. Preferred snapping rule passed to
#'   \code{\link{parcel.raster.value}} (default \code{"in"}).
#' @param clip.touches Logical. If \code{TRUE} (default), cells touched by
#'   the parcel boundary are included in the mask.
#' @param raster.FUN Function used to summarise each raster's clipped values
#'   (default \code{mean}).
#' @param raster.digits Integer. Decimal places to round each extracted value
#'   to (default \code{0}).
#' @param skip.crs Logical. If \code{FALSE} (default), stops with an error
#'   when a raster and \code{v.parcel} have different CRS.
#' @param verbose Logical. If \code{TRUE} (default), prints loading/progress
#'   messages.
#'
#' @return Named numeric vector of erosivity values, one per period, named
#'   with the period labels from \code{\link{period.labeller}}.
#'
#' @seealso \code{\link{parcel.raster.value}}, \code{\link{period.labeller}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
get.parcel.erosivity <- function(
    r.erosivity,
    v.parcel,
    year,
    resolution       = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    clip.method      = "mask",
    clip.snap        = "in",
    clip.touches     = TRUE,
    raster.FUN       = mean,
    raster.digits    = 0,
    skip.crs         = FALSE,
    verbose          = TRUE
){

  # ----- Input validation -----

  resolution <- match.arg(resolution)

  # Get the expected number of file in r.erosivity
  period.length <- fieldcoveR::period.labeller(year = year, resolution = resolution, type = "duration")

  if ( length(r.erosivity) != period.length) {
    stop("The number of expected files in `r.erosivity` differs from `resolution` (", resolution, ") what is expected (", length(r.erosivity), " != ", period.length, ").")
  }


  if (is.character(r.erosivity)) {
    missing.files <- r.erosivity[!file.exists(r.erosivity)]
    if (length(missing.files) > 0) {
      stop(
        "The following file path(s) provided for `r.erosivity` do not exist:\n",
        paste(" -", missing.files, collapse = "\n")
      )
    }

    if (verbose) message("Loading ", length(r.erosivity), " raster(s) for `r.erosivity`.")
    r.erosivity <- terra::rast(r.erosivity)

  } else if (inherits(r.erosivity, "SpatRaster")) {
    # already a SpatRaster (single- or multi-layer): nothing to do

  } else if (is.list(r.erosivity) && all(sapply(r.erosivity, inherits, "SpatRaster"))) {
    # list of SpatRaster objects -> combine into a single multi-layer SpatRaster
    r.erosivity <- terra::rast(r.erosivity)

  } else {
    stop(
      "`r.erosivity` must be one of:\n",
      "  - a SpatRaster object (single- or multi-layer),\n",
      "  - a character vector of file paths to raster files, or\n",
      "  - a list of SpatRaster objects."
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


  # ----- Extract all resolution-wise erosivity values -----
  val.ero <- c()

  for (i in seq_len(period.length)) {

    # ---- CRS CHECK / REPROJECTION ----
    if (!skip.crs) {
      if (!terra::same.crs(r.erosivity[[i]], v.parcel)) {
        stop(
          "CRS mismatch:\n",
          "  Raster : ", terra::crs(r.erosivity[[i]],  proj = TRUE), "\n",
          "  Vector : ", terra::crs(v.parcel, proj = TRUE), "\n",
          "Reproject one input before clipping (see terra::project)."
        )
      }
    }

    val.ero[i] <- fieldcoveR::parcel.raster.value(
      r.value          = r.erosivity[[i]],
      v.parcel         = v.parcel,
      clip.method      = clip.method,
      clip.snap        = clip.snap,
      clip.touches     = clip.touches,
      FUN              = raster.FUN,
      round.digits     = raster.digits,
      skip.crs         = skip.crs,
      verbose          = verbose
    )

  }

  # Generate appropriate labels
  new.labels <- fieldcoveR::period.labeller(
    year       = year,
    resolution = resolution,
    type       = "unique"
  )

  names(val.ero) <- new.labels

  return(val.ero)
}

