#' Extract Parcel Polygon(s) from a SpatVector
#'
#' Retrieves one or multiple parcel polygons from a SpatVector object or file
#' based on parcel identifier(s). Returns a single SpatVector for single queries
#' or a named list of SpatVectors for multiple queries, preserving traceability.
#'
#' @param parcel.id
#'   Character string or numeric/character vector specifying parcel identifier(s).
#'   Coerced to character internally. Single value triggers simplified return format.
#'
#' @param v.parcels
#'   Either a `SpatVector` object or a file path (character) to a vector file
#'   (e.g., GeoPackage, Shapefile, GeoJSON).
#'
#' @param v.id.column
#'   Character string naming the column in `v.parcels` containing unique
#'   parcel identifiers. Must exist in the input SpatVector.
#'
#' @param verbose
#'   Logical. If `TRUE`, prints loading messages and warnings for missing or
#'   duplicate parcel matches. Default: `TRUE`.
#'
#' @return
#'   **Single query** (`length(parcel.id) == 1`): Returns a `SpatVector` containing
#'   all matching polygon(s). Empty `SpatVector` if no match found.
#'
#'   **Multiple queries** (`length(parcel.id) > 1`): Returns a named list of
#'   `SpatVector` objects, with names corresponding to input `parcel.id` values.
#'   Individual list elements may be empty if no match exists for that ID.
#'
#' @details
#'   - Vectorised extraction maximises efficiency for multiple parcel IDs.
#'   - Handles duplicates gracefully (returns all matching polygons).
#'   - Column existence is validated before extraction.
#'   - File paths are loaded only once per function call.
#'
#' @examples
#'   \dontrun{
#'   # Load parcel vector
#'   v.parcels <- terra::vect("parcels.gpkg")
#'
#'   # Single parcel extraction
#'   parcel.001 <- get.parcel.polygon(
#'     parcel.id = "P001",
#'     v.parcels = v.parcels,
#'     v.id.column = "parcel_code"
#'   )
#'
#'   # Multiple parcel extraction
#'   multiple.parcels <- get.parcel.polygon(
#'     parcel.id = c("P001", "P002", "P003"),
#'     v.parcels = v.parcels,
#'     v.id.column = "parcel_code"
#'   )
#'   # Returns: list(P001 = SpatVector, P002 = SpatVector, P003 = SpatVector)
#'   }
#'
#' @seealso [terra::vect()], [terra::subset()]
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
        setNames(rep(list(terra::vect()), length(parcel.id)), parcel.id)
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
