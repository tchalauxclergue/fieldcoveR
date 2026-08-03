#' Extract Parcel Polygon(s) from a SpatVector
#'
#' Retrieves one or more parcel polygons from a SpatVector (or a file path to
#' one) by matching \code{parcel.id} against \code{v.id.column}.
#'
#' @param parcel.id Character or numeric vector of parcel identifier(s) to
#'   look up. A single value returns a \code{SpatVector} directly; multiple
#'   values return a named list.
#' @param v.parcels Either a \code{SpatVector} object or a file path
#'   (character) to a vector file (e.g. GeoPackage, Shapefile, GeoJSON).
#' @param v.id.column Character. Column name in \code{v.parcels} containing
#'   the parcel identifiers.
#' @param verbose Logical. If \code{TRUE} (default), prints a loading message
#'   and warns about missing or duplicate matches.
#'
#' @return
#'   If \code{length(parcel.id) == 1}: a \code{SpatVector} with the matching
#'   polygon(s) (empty if none match).
#'
#'   If \code{length(parcel.id) > 1}: a named list of \code{SpatVector}
#'   objects, one per \code{parcel.id} (empty \code{SpatVector} for IDs with
#'   no match).
#'
#' @examples
#' \dontrun{
#' v.parcels <- terra::vect("parcels.gpkg")
#'
#' get.parcel.polygon(
#'   parcel.id   = "DEBYLI8648000009",
#'   v.parcels   = v.parcels,
#'   v.id.column = "field_id"
#' )
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
get.parcel.polygon <- function(
    parcel.id,
    v.parcels,
    v.id.column,
    verbose = TRUE
){

  # ----- Input validation -----
  if (is.character(v.parcels)) {
    if (!file.exists(v.parcels)) {
      stop("File path provided for 'v.parcels' does not exist: ", v.parcels)
    }
    if (verbose) { message("Loading 'v.parcels' from: ", v.parcels) }
    v.parcels <- terra::vect(v.parcels)
  } else if (!inherits(v.parcels, "SpatVector")) {
    stop(
      "'v.parcels' must be either a SpatVector object or a valid file path (character)."
    )
  }

  # Validate ID column exists
  if (!v.id.column %in% names(v.parcels)) {
    stop("ID column '", v.id.column, "' does not exist in 'v.parcels'. Available columns: ", paste(names(v.parcels), collapse = ", "))
  }

  # ----- Normalise input -----
  is.single.query <- length(parcel.id) == 1
  parcel.id <- as.character(parcel.id)  # Coerce to character (handles numeric input)

  # ----- Extract parcel indices (vectorised) -----
  id.column.values <- v.parcels[[v.id.column]]

  indices.list <- lapply(
    parcel.id,
    function(pid) which(id.column.values == pid)
  )
  names(indices.list) <- parcel.id

  # ----- Warnings for missing/duplicate parcels -----
  if (verbose) {
    for (pid in parcel.id) {
      idx_count <- length(indices.list[[pid]])
      if (idx_count == 0) {
        warning("No polygon found for parcel.id = '", pid, "'")
      } else if (idx_count > 1) {
        warning(idx_count, " polygons found for parcel.id = '", pid, "'")
      }
    }
  }

  # ----- Extract and return -----
  indices.list <- unlist(indices.list, use.names = FALSE)

  if (length(indices.list) == 0) {
    warning("No polygons found for any requested parcel ID.")
    return(
      if (is.single.query) {
        terra::vect()
      } else {
        stats::setNames(rep(list(terra::vect()), length(parcel.id)), parcel.id)
      }

    )
  }

  field.parcels <- v.parcels[indices.list, ]

  if (is.single.query) {
    return(field.parcels)
  } else {
    result <- lapply(
      parcel.id,
      function(pid) {
        idx <- indices.list[[pid]]
        if (length(idx) == 0) { terra::vect() } else {v.parcels[idx, ] }
      }
    )
    names(result) <- parcel.id
    return(result)
  }
}
