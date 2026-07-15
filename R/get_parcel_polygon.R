get.parcel.polygon <- function(
    parcel.id,
    v.parcels,
    v.id.column,
    verbose = TRUE
){

  # ----- Input validation -----
  if (is.character(v.parcels)) {
    if (!file.exists(v.parcels)) {
      stop("The file path provided for `v.parcels` does not exist: ", v.parcels)
    }
    if (verbose) { message("Loading `v.parcels` from path: ", v.parcels) }
    v.parcels <- terra::vect(v.parcels)

  } else if (!inherits(v.parcels, "SpatVector")) {
    stop(
      "`v.parcels` must be either:\n",
      "  - a SpatVector object, or\n",
      "  - a valid file path (character string) to a vector file."
    )
  }


  # ----- Extract parcel index ----

  index <- base::which(v.parcels[[v.id.column]] == parcel.id)

  if (length(index) < 1) {
    warning("No polygon correspond to `parcel.id = ",  parcel.id,"` was found.")
  } else if (length(index) > 1) {
    warning("A total of ", length(index), " polygons correponding to `parcel.id = ",  parcel.id,"` were found.")
  }

  # ----- Extract parcel polygon -----

  field.parcel <- v.parcels[index, ]

  return(field.parcel)
}
