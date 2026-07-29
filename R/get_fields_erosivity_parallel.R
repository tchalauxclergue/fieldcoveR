#' Extract Period-Wise Rainfall Erosivity Values for All Fields at Once (Parallel Version)
#'
#' @description
#' Parallel counterpart of \code{\link{get.fields.erosivity}}: distributes the
#' per-period \code{\link[terra]{extract}} calls (one per month/week/etc.)
#' across worker processes instead of running them one after another. Each
#' period is independent of the others (same fields, same raster stack, just
#' a different layer), so this parallelises cleanly even though the number of
#' periods is typically small (e.g. 12 for monthly resolution).
#'
#' @details
#' For a large region, erosivity extraction can become the dominant cost of
#' the whole C-factor computation once the per-field/per-crop loop itself has
#' been parallelised (see \code{\link{compute.fields.Cfactor.parallel}}) -
#' this function addresses that specific bottleneck.
#'
#' Uses the same PSOCK-cluster/\code{terra::wrap()} approach as
#' \code{\link{compute.fields.Cfactor.parallel}}. If \code{cl} is supplied
#' (an existing cluster), it is reused and left running - the caller is
#' responsible for stopping it. If \code{cl = NULL} (default), a temporary
#' cluster is created and stopped automatically before returning.
#'
#' @param r.erosivity,v.fields,col.v.fields.id,year,resolution,clip.touches,raster.FUN,raster.digits,skip.crs,verbose
#'   Same as in \code{\link{get.fields.erosivity}}.
#' @param n.cores Integer. Number of parallel worker processes to use if
#'   \code{cl = NULL} (default \code{max(1, parallel::detectCores() - 1)}).
#'   Ignored if \code{cl} is supplied.
#' @param cl An existing \code{parallel} cluster to reuse, or \code{NULL}
#'   (default) to create and manage a temporary one for this call only.
#'
#' @return Same as \code{\link{get.fields.erosivity}}: a data.frame with one
#'   row per field and one column per period.
#'
#' @seealso \code{\link{get.fields.erosivity}}, \code{\link{compute.fields.Cfactor.parallel}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
get.fields.erosivity.parallel <- function(
    r.erosivity,
    v.fields,
    col.v.fields.id,
    year,
    resolution       = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    clip.touches     = TRUE,
    raster.FUN       = mean,
    raster.digits    = 0,
    skip.crs         = FALSE,
    verbose          = FALSE,
    n.cores          = max(1, parallel::detectCores() - 1),
    cl               = NULL
){

  start.time.parallel <- Sys.time()

  # ----- Input validation -----

  resolution <- match.arg(resolution)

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

  if (!skip.crs && !terra::same.crs(r.erosivity, v.fields)) {
    stop(
      "CRS mismatch:\n",
      "  Raster : ", terra::crs(r.erosivity, proj = TRUE), "\n",
      "  Vector : ", terra::crs(v.fields, proj = TRUE), "\n",
      "Reproject one input before extracting (see SedConnectivity::r.reproject)."
    )
  }

  field.ids <- unlist(v.fields[[col.v.fields.id]])


  # ===========================================================================
  # ----- Set up (or reuse) the parallel cluster -----
  # ===========================================================================

  manage.cluster <- is.null(cl)

  if (manage.cluster) {

    n.cores <- min(as.integer(n.cores), max(1L, parallel::detectCores()), period.length)

    message("Setting up ", n.cores, " parallel worker(s) for erosivity extraction...")

    cl <- parallel::makeCluster(n.cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)

    parallel::clusterEvalQ(cl, { library(terra); NULL })
  }

  # terra objects cannot be sent across processes as live pointers - pack
  # them into a plain, serialisable representation first.
  r.erosivity.packed <- terra::wrap(r.erosivity)
  v.fields.packed     <- terra::wrap(v.fields)

  parallel::clusterExport(
    cl,
    varlist = c("r.erosivity.packed", "v.fields.packed", "clip.touches", "raster.FUN"),
    envir   = environment()
  )

  # Unwrap once per worker (not once per period).
  parallel::clusterEvalQ(cl, {
    .ero.raster <- terra::unwrap(r.erosivity.packed)
    .ero.fields <- terra::unwrap(v.fields.packed)
    NULL
  })

  extract.one.period <- function(i) {
    terra::extract(
      x       = .ero.raster[[i]],
      y       = .ero.fields,
      fun     = raster.FUN,
      na.rm   = TRUE,
      touches = clip.touches,
      ID      = FALSE
    )[[1]]
  }
  # Detach from this call's local frame (see compute.fields.Cfactor.parallel()
  # for why): the free variables it needs were already placed on each worker
  # via clusterExport()/clusterEvalQ(), above.
  environment(extract.one.period) <- new.env(parent = globalenv())


  # ===========================================================================
  # ----- Run in parallel -----
  # ===========================================================================

  # See compute.fields.Cfactor.parallel() for why a live per-task progress
  # bar (e.g. via pbapply) is avoided here: a plain static-dispatch
  # parallel::parLapply() call is reported with a simple start/finish message
  # and total elapsed time instead of a running bar.

  message("Extracting erosivity for all ", length(field.ids), " fields at once, ", period.length, " period(s) in parallel across ", length(cl), " worker(s)...")

  val.ero <- parallel::parLapply(cl = cl, X = seq_len(period.length), fun = extract.one.period)

  # The unwrapped raster/vector copies on each worker (.ero.raster,
  # .ero.fields) are only needed for the extraction above. If 'cl' is a
  # shared cluster reused afterwards (e.g. by compute.fields.Cfactor.parallel()
  # for the field/crop loop), leaving them in place would hold that memory on
  # every worker for the rest of the run for no reason - so always clean them
  # up here rather than only when this function owns the cluster.
  parallel::clusterEvalQ(cl, {
    rm(list = intersect(c(".ero.raster", ".ero.fields", "r.erosivity.packed", "v.fields.packed"), ls(envir = .GlobalEnv)), envir = .GlobalEnv)
    gc()
    NULL
  })

  val.ero <- round(as.data.frame(val.ero), digits = raster.digits)

  new.labels <- CoveR::period.labeller(
    year       = year,
    resolution = resolution,
    type       = "unique"
  )

  names(val.ero) <- new.labels
  row.names(val.ero) <- field.ids

  elapsed <- as.numeric(difftime(Sys.time(), start.time.parallel, units = "secs"))
  message(
    "...done in ",
    sprintf("%02d:%02d:%02d", floor(elapsed / 3600), floor((elapsed %% 3600) / 60), round(elapsed %% 60))
  )


  return(val.ero)
}
