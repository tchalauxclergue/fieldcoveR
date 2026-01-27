#' Reproject Multiple Rasters in Batch
#'
#' Reprojects a list of rasters or all rasters in a directory to a target CRS.
#' Handles parallel processing, progress tracking, and error management.
#'
#' @param input Either:
#'   - Character vector: Paths to raster files
#'   - Character: Directory path containing rasters (will find all .tif files)
#'   - List of SpatRaster objects
#' @param target Either:
#'   - SpatRaster or SpatVector: Extract CRS from this object
#'   - Character: CRS string (PROJ4, WKT, or EPSG code)
#' @param crs Character. Alternative way to specify target CRS
#' @param method Character. Resampling method. Default: "bilinear"
#' @param res Numeric vector. Target resolution. Default: NULL (preserve)
#' @param align.reference SpatRaster. Reference for grid alignment. Default: missing
#' @param mask.after Logical. Apply original extent mask? Default: FALSE
#' @param gdal.options Character vector. GDAL options. Default: c("COMPRESS=LZW", "PREDICTOR=2")
#' @param datatype Character. Output data type. Default: NULL (preserve)
#' @param save.dir Character. Output directory. If missing, returns list of SpatRasters
#' @param filename.prefix Character. Prefix for output filenames. Default: ""
#' @param filename.suffix Character. Suffix for output filenames (before extension). Default: "_reproj"
#' @param pattern Character. Regex pattern to filter input files (if input is directory). Default: "\\.tif$"
#' @param recursive Logical. Search subdirectories? Default: FALSE
#' @param overwrite Logical. Overwrite existing files? Default: TRUE
#' @param parallel Logical. Use parallel processing? Default: FALSE
#' @param n.cores Integer. Number of cores for parallel processing. Default: parallel::detectCores() - 1
#' @param stop.on.error Logical. Stop batch if one file fails? Default: FALSE
#' @param return.results Logical. Return list of results? Default: TRUE
#' @param verbose Logical. Print progress? Default: TRUE
#'
#' @return If save.dir provided: data.frame with processing summary
#'         If save.dir missing: list of reprojected SpatRasters
#'
#' @details
#' **Processing Workflow:**
#' \enumerate{
#'   \item Identify input files/rasters
#'   \item Validate all inputs
#'   \item Process each raster (sequential or parallel)
#'   \item Generate summary report
#' }
#'
#' **Output Filename Logic:**
#' - Original: "data/temperature.tif"
#' - Output: "output/[prefix]temperature[suffix].tif"
#' - Example: "output/processed_temperature_reproj.tif"
#'
#' **Error Handling:**
#' - If stop.on.error = TRUE: Stops at first error
#' - If stop.on.error = FALSE: Logs error and continues
#'
#' @examples
#' # Example 1: Process directory of files
#' results <- raster.reproject.batch(
#'   input = "data/slr_monthly/",
#'   target = study.area,
#'   method = "bilinear",
#'   save.dir = "output/slr_reprojected/",
#'   filename.suffix = "_utm33n",
#'   verbose = TRUE
#' )
#'
#' # Example 2: Process specific files with parallel processing
#' files <- c("data/dem.tif", "data/slope.tif", "data/aspect.tif")
#' results <- raster.reproject.batch(
#'   input = files,
#'   crs = "EPSG:32633",
#'   res = 30,
#'   save.dir = "output/terrain/",
#'   parallel = TRUE,
#'   n.cores = 4
#' )
#'
#' # Example 3: Keep results in memory
#' rasters.list <- list(r1, r2, r3)
#' reprojected.list <- raster.reproject.batch(
#'   input = rasters.list,
#'   target = reference.raster,
#'   align.reference = reference.raster
#' )
#'
#' # Example 4: Process with custom filename pattern
#' results <- raster.reproject.batch(
#'   input = "data/landsat/",
#'   pattern = "^LC08.*B[1-7]\\.tif$",  # Only Landsat bands 1-7
#'   target = study.area,
#'   save.dir = "output/landsat_reproj/",
#'   filename.prefix = "proj_",
#'   parallel = TRUE
#' )
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export

raster.reproject.batch <- function(
    input,
    target,
    crs,
    method = "bilinear",
    res = NULL,
    align.reference,
    mask.after = FALSE,
    datatype = "FLT4S",
    gdal.options = c("COMPRESS=LZW", "PREDICTOR=2"),
    save.dir,
    filename.prefix = "",
    filename.suffix = "_reproj",
    pattern = "\\.tif$",
    recursive = FALSE,
    overwrite = TRUE,
    parallel = FALSE,
    n.cores = parallel::detectCores() - 1,
    stop.on.error = FALSE,
    return.results = TRUE,
    verbose = TRUE
) {

  require(terra)

  # ---- HEADER ----
  start.time.total <- Sys.time()


  # ---- EVALUATE missing() AT PARENT LEVEL ----
  # This is critical because missing() only works in the function that receives the argument

  has.target <- !missing(target)
  has.crs <- !missing(crs)
  has.align <- !missing(align.reference)
  has.save.dir <- !missing(save.dir)

  # Validate CRS specification
  if (!has.target && !has.crs) {
    stop("Must provide either 'target' or 'crs' argument")
  }

  if (has.target && has.crs) {
    warning("Both 'target' and 'crs' provided. Using 'target' and ignoring 'crs'")
    has.crs <- FALSE
  }


  # ---- IDENTIFY INPUT FILES ----

  input.files <- NULL
  input.rasters <- NULL
  input.type <- NULL

  if (is.character(input) && length(input) == 1 && dir.exists(input)) {

    # Case 1: Directory path
    input.type <- "directory"
    input.files <- list.files(
      path = input,
      pattern = pattern,
      full.names = TRUE,
      recursive = recursive
    )

    if (length(input.files) == 0) {
      stop("No files found in directory '", input, "' matching pattern '", pattern, "'")
    }

    if (verbose) {
      cat("Input type: Directory\n")
      cat("Directory:", input, "\n")
      cat("Pattern:", pattern, "\n")
      cat("Files found:", length(input.files), "\n\n")
    }

  } else if (is.character(input)) {

    # Case 2: Vector of file paths
    input.type <- "files"
    input.files <- input

    # Validate files exist
    missing.files <- input.files[!file.exists(input.files)]
    if (length(missing.files) > 0) {
      stop("The following files do not exist:\n", paste(missing.files, collapse = "\n"))
    }

    if (verbose) {
      cat("Input type: File list\n")
      cat("Files provided:", length(input.files), "\n\n")
    }

  } else if (is.list(input)) {

    # Case 3: List of SpatRaster objects
    input.type <- "rasters"
    input.rasters <- input

    # Validate all are SpatRasters
    are.rasters <- sapply(input.rasters, function(x) inherits(x, "SpatRaster"))
    if (!all(are.rasters)) {
      stop("All elements in 'input' list must be SpatRaster objects")
    }

    if (verbose) {
      cat("Input type: SpatRaster list\n")
      cat("Rasters provided:", length(input.rasters), "\n\n")
    }

  } else {
    stop("'input' must be: directory path, vector of file paths, or list of SpatRasters")
  }


  # ---- PREPARE OUTPUT DIRECTORY ----

  write.to.disk <- has.save.dir

  if (write.to.disk) {

    if (!dir.exists(save.dir)) {
      if (verbose) cat("Creating output directory:", save.dir, "\n")
      dir.create(save.dir, recursive = TRUE, showWarnings = FALSE)
    }

    if (verbose) cat("Output directory:", save.dir, "\n\n")

  } else {
    if (verbose) cat("No save.dir specified - results will be kept in memory\n\n")
  }


  # ---- DETERMINE NUMBER OF ITEMS TO PROCESS ----

  n.items <- if (!is.null(input.files)) length(input.files) else length(input.rasters)

  if (verbose) {
    cat("Items to process:", n.items, "\n")
    cat("Processing mode:", if (parallel) paste0("Parallel (", n.cores, " cores)") else "Sequential", "\n")
    cat("Resampling method:", method, "\n")
    if (!is.null(res)) cat("Target resolution:", paste(res, collapse = " x "), "\n")
    if (has.target) cat("Target CRS: from reference object\n")
    if (has.crs) cat("Target CRS:", crs, "\n")
    if (has.align) cat("Grid alignment: ENABLED\n")
    cat("\n")
  }


  # ---- DEFINE PROCESSING FUNCTION ----

  process.single <- function(i, show.progress = TRUE) {

    # Initialize result tracking
    result.info <- list(
      index = i,
      success = FALSE,
      input.file = NA,
      output.file = NA,
      error = NA,
      processing.time = NA
    )

    start.time.item <- Sys.time()

    tryCatch({

      # Load raster
      if (!is.null(input.files)) {
        input.path <- input.files[i]
        result.info$input.file <- basename(input.path)

        if (show.progress) cat(sprintf("[%d/%d] Processing: %s\n", i, n.items, basename(input.path)))

        r <- terra::rast(input.path)

        # Determine output filename
        base.name <- tools::file_path_sans_ext(basename(input.path))
        output.filename <- paste0(filename.prefix, base.name, filename.suffix, ".tif")

      } else {
        r <- input.rasters[[i]]
        result.info$input.file <- paste0("raster_", i)

        if (show.progress) cat(sprintf("[%d/%d] Processing: raster %d\n", i, n.items, i))

        # Use generic name for output
        output.filename <- paste0(filename.prefix, "raster_", i, filename.suffix, ".tif")
      }

      result.info$output.file <- output.filename

      # Build arguments for raster.reproject()
      reproject.args <- list(
        x = r,
        method = method,
        res = res,
        mask.after = mask.after,
        gdal.options = gdal.options,
        datatype = datatype,
        overwrite = overwrite,
        verbose = FALSE
      )

      # Add target/crs based on flags evaluated at parent level
      if (has.target) {
        reproject.args$target <- target
      } else if (has.crs) {
        reproject.args$crs <- crs
      }

      # Add alignment based on flag
      if (has.align) {
        reproject.args$align.reference <- align.reference
      }

      # Add save parameters if writing to disk
      if (write.to.disk) {
        reproject.args$filename <- output.filename
        reproject.args$save.dir <- save.dir
      }

      # Execute reprojection
      r.reproj <- do.call(CoveR::raster.reproject, reproject.args)

      # Record success
      result.info$success <- TRUE
      result.info$processing.time <- as.numeric(difftime(Sys.time(), start.time.item, units = "secs"))

      if (show.progress) {
        cat(sprintf("    Completed in %.2f seconds\n", result.info$processing.time))
      }

      # Return result
      if (return.results && !write.to.disk) {
        return(list(info = result.info, raster = r.reproj))
      } else {
        return(list(info = result.info, raster = NULL))
      }

    }, error = function(e) {

      result.info$error <- as.character(e$message)

      if (show.progress) {
        cat(sprintf("  ✗ ERROR: %s\n", e$message))
      }

      if (stop.on.error) {
        stop("Processing stopped due to error in item ", i, ": ", e$message)
      }

      return(list(info = result.info, raster = NULL))
    })
  }


  # ---- EXECUTE PROCESSING ----

  if (verbose) {
    cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
    cat("Starting processing...\n\n")
  }

  if (parallel && n.items > 1) {

    # Parallel processing
    if (verbose) cat("Initializing parallel processing...\n")

    cl <- parallel::makeCluster(n.cores)

    # Prepare variables to export
    export.vars <- c(
      "raster.reproject",
      "method", "res", "mask.after", "gdal.options", "datatype",
      "filename.prefix", "filename.suffix", "overwrite",
      "write.to.disk", "return.results", "input.files", "input.rasters",
      "n.items", "stop.on.error", "has.target", "has.crs", "has.align"
    )

    # Add conditional variables
    if (has.target) export.vars <- c(export.vars, "target")
    if (has.crs) export.vars <- c(export.vars, "crs")
    if (has.align) export.vars <- c(export.vars, "align.reference")
    if (write.to.disk) export.vars <- c(export.vars, "save.dir")

    # Export to cluster
    parallel::clusterExport(cl, varlist = export.vars, envir = environment())

    # Load terra on each worker
    parallel::clusterEvalQ(cl, library(terra))

    # Process in parallel
    results.list <- parallel::parLapply(
      cl = cl,
      X = 1:n.items,
      fun = process.single,
      show.progress = FALSE
    )

    parallel::stopCluster(cl)

    if (verbose) cat("\nParallel processing completed\n")

  } else {

    # Sequential processing
    results.list <- lapply(1:n.items, process.single, show.progress = verbose)
  }


  # ---- COMPILE RESULTS ----

  if (verbose) {
    cat("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
    cat("Compiling results...\n\n")
  }

  # Extract info from results
  results.info <- lapply(results.list, function(x) x$info)
  results.df <- do.call(rbind, lapply(results.info, as.data.frame))

  # Calculate summary statistics
  n.success <- sum(results.df$success)
  n.failed <- n.items - n.success
  total.time <- as.numeric(difftime(Sys.time(), start.time.total, units = "secs"))
  avg.time <- mean(results.df$processing.time[results.df$success], na.rm = TRUE)


  # ---- PRINT SUMMARY ----

  if (verbose) {
    cat(sprintf("Total items:        %d\n", n.items))
    cat(sprintf("Successful:         %d (%.1f%%)\n", n.success, 100 * n.success / n.items))
    cat(sprintf("Failed:             %d (%.1f%%)\n", n.failed, 100 * n.failed / n.items))
    cat(sprintf("Total time:         %.2f seconds\n", total.time))
    cat(sprintf("Average time/item:  %.2f seconds\n", avg.time))
    cat("\n")

    if (n.failed > 0) {
      cat("Failed items:\n")
      failed.items <- results.df[!results.df$success, c("input.file", "error")]
      print(failed.items, row.names = FALSE)
      cat("\n")
    }

    if (write.to.disk) {
      cat("Output location:", save.dir, "\n")

      # Calculate total output size
      output.files <- file.path(save.dir, results.df$output.file[results.df$success])
      if (length(output.files) > 0 && all(file.exists(output.files))) {
        total.size.mb <- sum(file.size(output.files)) / 1024^2
        cat(sprintf("Total output size:  %.2f MB\n", total.size.mb))
      }
    }

    cat("\n")
  }


  # ---- RETURN RESULTS ----

  if (return.results && !write.to.disk) {
    # Return list of rasters
    rasters.list <- lapply(results.list, function(x) x$raster)
    names(rasters.list) <- results.df$input.file

    return(list(
      rasters = rasters.list,
      summary = results.df
    ))

  } else {
    # Return summary dataframe
    return(results.df)
  }
}
