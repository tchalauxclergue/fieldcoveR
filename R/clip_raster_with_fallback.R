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

