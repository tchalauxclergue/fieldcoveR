#' Extract Period-Wise Rainfall Erosivity Values for All Fields at Once
#'
#' Vectorised counterpart to \code{\link{get.parcel.erosivity}}: instead of
#' clipping each period raster to one field at a time, summarises each
#' period raster over all of \code{v.fields} in a single
#' \code{\link[terra]{extract}} call. For a catchment with many fields, this
#' is dramatically faster than looping field-by-field, since the cost no
#' longer scales with the number of fields - only with the number of periods.
#'
#' @param r.erosivity A \code{SpatRaster} (single- or multi-layer), a
#'   character vector of raster file paths, or a list of \code{SpatRaster}
#'   objects. Must contain exactly one layer per period of \code{resolution}
#'   in \code{year}, in chronological order.
#' @param v.fields A \code{SpatVector} of field polygons, or a file path to
#'   one. Must contain unique field IDs.
#' @param col.v.fields.id Character. Column name in \code{v.fields} holding
#'   the field identifiers.
#' @param year Single numeric. Year the rasters in \code{r.erosivity} span.
#' @param resolution Character. Temporal resolution of \code{r.erosivity},
#'   one of \code{"day"}, \code{"week"}, \code{"2-week"}, \code{"month"},
#'   \code{"2-month"}, \code{"3-month"}, \code{"4-month"}, \code{"6-month"},
#'   or \code{"year"}. Matched via \code{match.arg()}.
#' @param clip.touches Logical. If \code{TRUE} (default), cells touched by a
#'   field's boundary are included (passed as \code{touches} to
#'   \code{\link[terra]{extract}}).
#' @param raster.FUN Function used to summarise each field's cell values per
#'   period (default \code{mean}).
#' @param raster.digits Integer. Decimal places to round each extracted value
#'   to (default \code{0}).
#' @param skip.crs Logical. If \code{FALSE} (default), stops with an error
#'   when a raster and \code{v.fields} have different CRS.
#' @param verbose Logical. If \code{TRUE} (default), prints loading/progress
#'   messages.
#'
#' @return A data.frame with one row per field (named by the field IDs in
#'   \code{col.v.fields.id}, in the same order as \code{v.fields}) and one
#'   column per period, named with the period labels from
#'   \code{\link{period.labeller}}.
#'
#' @seealso \code{\link{get.parcel.erosivity}}, \code{\link{period.labeller}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
get.fields.erosivity <- function(
    r.erosivity,
    v.fields,
    col.v.fields.id,
    year,
    resolution       = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    clip.touches     = TRUE,
    raster.FUN       = mean,
    raster.digits    = 0,
    skip.crs         = FALSE,
    verbose          = TRUE
){

  # ----- Input validation -----

  resolution <- match.arg(resolution)

  # Get the expected number of file in r.erosivity
  period.length <- CoveR::period.labeller(year = year, resolution = resolution, type = "duration")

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

  if (is.character(v.fields)) {
    if (!file.exists(v.fields)) {
      stop("The file path provided for `v.fields` does not exist: ", v.fields)
    }
    if (verbose) message("Loading `v.fields` from path: ", v.fields)
    v.fields <- terra::vect(v.fields)

  } else if (!inherits(v.fields, "SpatVector")) {
    stop(
      "`v.fields` must be either:\n",
      "  - a SpatVector object, or\n",
      "  - a valid file path (character string) to a vector file."
    )
  }

  if (!col.v.fields.id %in% names(v.fields)) {
    stop("ID column '", col.v.fields.id, "' does not exist in 'v.fields'. Available columns: ", paste(names(v.fields), collapse = ", "))
  }


  # ----- Extract all resolution-wise erosivity values, for all fields at once -----

  field.ids <- unlist(v.fields[[col.v.fields.id]])

  val.ero <- vector("list", period.length)

  # Always show progress here (regardless of 'verbose'): a run over many
  # fields/periods can otherwise look like it has silently hung.
  message("Extracting erosivity for all ", length(field.ids), " fields at once, period by period:")

  bar.width  <- 20
  n.zero     <- paste0("%0", nchar(period.length), "d")
  start.time <- Sys.time()

  for (i in seq_len(period.length)) {

    # ---- CRS CHECK / REPROJECTION ----
    if (!skip.crs) {
      if (!terra::same.crs(r.erosivity[[i]], v.fields)) {
        stop(
          "CRS mismatch:\n",
          "  Raster : ", terra::crs(r.erosivity[[i]],  proj = TRUE), "\n",
          "  Vector : ", terra::crs(v.fields, proj = TRUE), "\n",
          "Reproject one input before extracting (see SedConnectivity::r.reproject)."
        )
      }
    }

    val.ero[[i]] <- terra::extract(
      x       = r.erosivity[[i]],
      y       = v.fields,
      fun     = raster.FUN,
      na.rm   = TRUE,
      touches = clip.touches,
      ID      = FALSE
    )[[1]]

    elapsed   <- as.numeric(difftime(Sys.time(), start.time, units = "secs"))
    remaining <- (period.length - i) * (elapsed / i)
    pct       <- round(100 * i / period.length)
    filled    <- round(bar.width * i / period.length)
    bar       <- paste0(strrep("=", filled), strrep(" ", bar.width - filled))

    cat(
      "\r  Extracting erosivity [", bar, "] ", sprintf(n.zero, i), "/", period.length, " (", pct, "%) | ",
      sprintf("%02d:%02d:%02d", floor(elapsed / 3600), floor((elapsed %% 3600) / 60), round(elapsed %% 60)), " | ETA: ",
      sprintf("%02d:%02d:%02d", floor(remaining / 3600), floor((remaining %% 3600) / 60), round(remaining %% 60)),
      "\033[K",
      sep = ""
    )
    utils::flush.console()
  }

  cat("\n")

  val.ero <- round(as.data.frame(val.ero), digits = raster.digits)

  # Generate appropriate labels
  new.labels <- CoveR::period.labeller(
    year       = year,
    resolution = resolution,
    type       = "unique"
  )

  names(val.ero) <- new.labels
  row.names(val.ero) <- field.ids

  return(val.ero)
}
