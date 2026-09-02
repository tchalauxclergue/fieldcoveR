#' Compute C-factor for multiple fields and crops (parallel version)
#'
#' @description
#' Parallel counterpart of \code{\link{compute.fields.Cfactor}}: computes the
#' same thing (RUSLE C-factor for every field/crop, standardised columns,
#' surface-weighted relative C-factors), but distributes the per-field
#' computation across multiple CPU cores instead of processing fields one at
#' a time. Intended for large regions (many thousands of field-crop
#' combinations) where the sequential version becomes a bottleneck.
#'
#' @details
#' \strong{What runs in parallel:} one worker task per field (all of that
#' field's crops are computed together in the same task, to keep tasks
#' reasonably sized). Loading reference tables and pre-loading erosivity
#' rasters still happens once, sequentially, in the main process before the
#' parallel dispatch - but extracting erosivity for every field at once is
#' itself parallelised via \code{\link{get.fields.erosivity.parallel}},
#' reusing the same cluster as the field/crop loop below it.
#'
#' \strong{Cluster mechanics:} uses a base \code{\link[parallel]{makeCluster}}
#' PSOCK cluster (works identically on Windows/Mac/Linux, unlike fork-based
#' clusters). \code{v.fields} is transferred to workers via
#' \code{\link[terra]{wrap}}/\code{\link[terra]{unwrap}} (required for
#' \code{terra} objects - they cannot be sent across processes as-is), once
#' per worker rather than once per field. All other shared reference data
#' (dictionary, phenology, SLR, C-factor, erosivity-per-field lookup table)
#' is sent to each worker once via \code{\link[parallel]{clusterExport}}
#' before dispatching any field, so only a field ID (a single string) is
#' actually transmitted per task.
#'
#' \strong{Progress and errors:} dispatch uses plain
#' \code{\link[parallel]{parLapply}} (static: the field list is split once
#' into one chunk per worker) rather than a live per-task progress bar -
#' polling workers one task at a time for a running bar has been observed to
#' cause runaway memory use on some setups while leaving CPU mostly idle.
#' Progress is instead reported as a start message and a finish message with
#' total elapsed time. \code{crop.errors} are collected per worker task and
#' combined after all workers finish, exactly like the sequential version's
#' \code{$crops.errors}.
#'
#' See \code{\link{compute.fields.Cfactor}} for the full description of
#' processing steps, missing-data handling and column naming - they are
#' identical here.
#'
#' @param year,period.focus,resolution,v.fields,col.v.fields.id,df.fields.crops,col.df.crops.id,col.df.crops.type,col.df.crops.surf,fields.management,col.management.id,col.management,management.default,df.dictionary,col.dictionary,col.dictionary.is.ovwint,col.dictionary.is.cov,ref.Cfactor,col.ref.Cfactor,col.ref.Cfactor.val,ref.pheno.data,col.ref.pheno,pheno.date.format,path.to.new.pheno,new.pheno.stage.codes,ref.new.pheno.data,col.new.pheno,col.new.pheno.val,ref.SLR.data,col.SLR,path.erosivity.data,r.erosivity.data,resolution.erosivity,stage.start,stage.end,all.stages,crop.stages,cover.stages,prep.stages,pheno.skip.format,round.digits,digits.field.surf,digits.erosivity,digits.rel.dur,digits.Cfac,r.file.format,save.dir,note,save.result,return.result,fileNA,fileEncoding,use.expected.cols
#'   Same as in \code{\link{compute.fields.Cfactor}}.
#' @param n.cores Integer. Number of parallel worker processes (default
#'   \code{max(1, parallel::detectCores() - 1)}, leaving one core free).
#' @param verbose Logical. If \code{TRUE} (default), prints start/finish
#'   messages (with total elapsed time) for each step and warnings about
#'   missing/failed field-crop combinations.
#' @param verbose.detailed Logical. Currently has no visible effect inside
#'   worker processes (their console output is not streamed back), kept for
#'   API compatibility with \code{\link{compute.fields.Cfactor}} (default
#'   \code{FALSE}).
#' @param ... Additional arguments passed to
#'   \code{\link{compute.field.crop.Cfactor}}.
#'
#' @return Same structure as \code{\link{compute.fields.Cfactor}}: a list
#'   with \code{crops}, \code{crops.relative}, \code{field.simplified},
#'   \code{missing.ids} and \code{crops.errors} (or \code{invisible(NULL)} if
#'   \code{return.result = FALSE}).
#'
#' @seealso \code{\link{compute.fields.Cfactor}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.fields.Cfactor.parallel <- function(
    year,
    period.focus             = "harvest",
    resolution,
    # Polygons information
    v.fields,
    col.v.fields.id,
    # Crop information
    df.fields.crops,
    col.df.crops.id,
    col.df.crops.type,
    col.df.crops.surf,
    # Management practice (optional)
    fields.management        = NULL,
    col.management.id        = "field.id",
    col.management           = "management",
    management.default       = "conventional",
    # Dictionary
    df.dictionary,
    col.dictionary,
    col.dictionary.is.ovwint = "is.overwintering",
    col.dictionary.is.cov    = "is.cover.crop",
    # reference annual C factor
    ref.Cfactor,
    col.ref.Cfactor,
    col.ref.Cfactor.val      = "Cfactor",
    # Phenology
    ref.pheno.data,
    col.ref.pheno,
    pheno.date.format        = "%d-%b",
    # New phenology
    path.to.new.pheno,
    new.pheno.stage.codes,
    ref.new.pheno.data,
    col.new.pheno,
    col.new.pheno.val,
    # Soil loss ratio
    ref.SLR.data,
    col.SLR,
    # Erosivity
    path.erosivity.data,
    r.erosivity.data         = NULL,
    resolution.erosivity     = NULL,
    # Phenological stages
    stage.start              = "SB",
    stage.end                = "H",
    all.stages               = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages              = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    cover.stages              = c("SB", "P10PrC", "P50PrC", "P75PrC"),
    prep.stages              = c("F"),
    pheno.skip.format        = "n.r.",
    round.digits              = 2,
    digits.field.surf        = 2,
    digits.erosivity         = 0,
    digits.rel.dur           = 4,
    digits.Cfac              = 2,
    r.file.format            = ".tif", # erosivity and phenology
    save.dir,
    note,
    save.result              = TRUE,
    return.result            = TRUE,
    fileNA                   = "NA",
    fileEncoding             = "",
    verbose                  = FALSE,
    verbose.detailed         = FALSE,
    use.expected.cols        = TRUE,
    # Parallel-specific
    n.cores                  = max(1, parallel::detectCores() - 1),
    ...
) {

  t.start <- Sys.time()

  dots <- list(...)

  # ----- In-put validation -----

  period.focus <- match.arg(period.focus, choices = c("harvest", "preparation"))
  resolution   <- match.arg(resolution, choices = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"))

  if (!is.numeric(n.cores) || length(n.cores) != 1 || n.cores < 1) {
    stop("'n.cores' must be a single positive integer.")
  }
  n.cores <- min(as.integer(n.cores), max(1L, parallel::detectCores()))

  # Find a location to save
  if (missing(save.dir)) {
    save.dir <- getwd()
  } else if (!dir.exists(save.dir)) {
    stop("'save.dir' do not exists")
  }

  # ----- Load data -----

  # fields polygons
  if (is.character(v.fields)) {
    v.fields <- terra::vect(v.fields)
  } else if (!inherits(v.fields, "SpatVector")) {
    stop("'v.fields' must be a file path (character) or SpatVector object")
  }

  # fields information
  if (is.character(df.fields.crops)) {
    df.fields.crops <- utils::read.csv(df.fields.crops)
  } else if (!is.data.frame(df.fields.crops)) {
    stop("'df.fields.crops' must be a file path (character) or data.frame")
  }

  if (is.character(df.dictionary)) {
    df.dictionary <- utils::read.csv(df.dictionary)
  } else if (!is.data.frame(df.dictionary)) {
    stop("'df.dictionary' must be a file path (character) or data.frame")
  }

  # annual C factor reference
  if (is.character(ref.Cfactor)) {
    ref.Cfactor <- utils::read.csv(ref.Cfactor)
  } else if (!is.data.frame(ref.Cfactor)) {
    stop("'ref.Cfactor' must be a file path (character) or data.frame")
  }

  # Phenology
  if (is.character(ref.pheno.data)) {
    ref.pheno.data <- utils::read.csv(ref.pheno.data)
  } else if (!is.data.frame(ref.pheno.data)) {
    stop("'ref.pheno.data' must be a file path (character) or data.frame")
  }

  # New phenology
  if (!missing(path.to.new.pheno)) {
    if (!is.character(path.to.new.pheno)) {
      stop("'path.to.new.pheno' must be a file path")
    }
  }

  if (!missing(ref.new.pheno.data)) {
    if (is.character(ref.new.pheno.data)) {
      ref.new.pheno.data <- utils::read.csv(ref.new.pheno.data)
    } else if (!is.data.frame(ref.new.pheno.data)) {
      stop("'ref.new.pheno.data' must be a file path (character) or data.frame")
    }
  }

  # Soil loss ratio
  if (is.character(ref.SLR.data)) {
    ref.SLR.data <- utils::read.csv(ref.SLR.data)
  } else if (!is.data.frame(ref.SLR.data)) {
    stop("'ref.SLR.data' must be a file path (character) or data.frame")
  }

  # Management practice of the fields (optional). A declaration list: the
  # fields it does not name are farmed under 'management.default', so 'has.management' -
  # and not the content of the list - is what decides whether the column
  # exists at all.
  has.management     <- !is.null(fields.management)
  management.lookup  <- if (has.management) {
    fieldcoveR::get.fields.management(
      fields.management = fields.management,
      col.management.id = col.management.id,
      col.management    = col.management,
      verbose           = verbose
    )
  } else { stats::setNames(character(0), character(0)) }
  col.management.eff <- if (has.management) { col.management } else { NULL }


  # ----- Adapt year to the period focus -----
  year.focus <- if (period.focus == "preparation") { year + 1 } else { year }


  # ----- Field ids -----

  all.fids <- unname(unlist(v.fields[[col.v.fields.id]]))
  all.fids <- all.fids[!is.na(all.fids)]

  if (anyDuplicated(all.fids)) {
    dup.fid <- all.fids[duplicated(all.fids)]

    stop('Duplicated field IDs detected.\n',
         '   > c("', paste(dup.fid, collapse = '", "'), '")',
         '\n Fields must have unique id.')
  }

  fids.crops <- df.fields.crops[[col.df.crops.id]]

  all.fids.obs <- all.fids[all.fids %in% fids.crops]

  missing.ids <- character(0)

  if (length(all.fids.obs) != length(all.fids)) {

    missing.ids <- setdiff(all.fids, all.fids.obs)

    warning(
      "No crop information for field IDs:\n",
      '     > c("', paste(missing.ids, collapse = '", "'), '")\n',
      "  C-factor skipped for ", length(missing.ids), " fields [", round(length(missing.ids)/length(all.fids)*100, 0),"%] (the vector is returned as '$missing.ids')"
    )
  }


  # ----- Crop information -----

  all.crop.info <- df.fields.crops[c(col.df.crops.id, col.df.crops.type, col.df.crops.surf)]
  df.fields.crops <- NULL

  all.crop.info[[col.df.crops.surf]] <- round(all.crop.info[[col.df.crops.surf]], digits = digits.field.surf)



  # ===========================================================================
  # ----- Set up the parallel cluster (reused for erosivity extraction and
  # ----- for the field/crop loop below, to avoid paying cluster-startup
  # ----- cost twice) -----
  # ===========================================================================

  message("\nSetting up ", n.cores, " parallel worker(s)...")


  cl <- parallel::makeCluster(n.cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)

  parallel::clusterEvalQ(cl, { library(fieldcoveR); NULL })



  # ===========================================================================
  # ----- Pre-load erosivity (if not provided) - sequential, already fast ----
  # ===========================================================================


  if (is.null(r.erosivity.data)) {

    if (!is.null(resolution.erosivity)) {
      resolution.erosivity <- match.arg(resolution.erosivity, choices = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"))
    } else {
      resolution.erosivity <- resolution
    }

    erosivity.pattern <- fieldcoveR::generate.date.patterns(
      year       = year,
      resolution = resolution.erosivity,
      verbose    = verbose.detailed
    )

    ref.info <- terra::crs(v.fields, describe = TRUE)
    ref.epsg.code <- paste0(ref.info$authority, ref.info$code)

    r.erosivity.data <- stats::setNames(lapply(erosivity.pattern, function(x) {
      fieldcoveR::get.or.cache.raster(
        patterns         = x,
        path.to.raw      = path.erosivity.data,
        file.format      = r.file.format,
        ref              = v.fields,
        epsg.code        = ref.epsg.code,
        save.dir         = save.dir,
        cache.subdir     = "fieldcoveR/Erosivity",
        verbose          = verbose,
        verbose.detailed = verbose.detailed
      )
    }),
    nm = erosivity.pattern)
  }

  if (is.null(resolution.erosivity)) {
    resolution.erosivity <- resolution
  }

  erosivity.year.focus <- if (period.focus == "preparation") { as.integer(year.focus - 1L) } else { as.integer(year.focus) }

  v.fields.obs <- v.fields[unlist(v.fields[[col.v.fields.id]]) %in% all.fids.obs, ]

  # Erosivity extraction is itself parallelised across periods (independent
  # terra::extract() calls), reusing the cluster set up above.
  all.fields.erosivity <- fieldcoveR::get.fields.erosivity.parallel(
    r.erosivity     = r.erosivity.data,
    v.fields        = v.fields.obs,
    col.v.fields.id = col.v.fields.id,
    year            = erosivity.year.focus,
    resolution      = resolution.erosivity,
    raster.digits   = digits.erosivity,
    skip.crs        = TRUE,
    verbose         = verbose,
    cl              = cl
  )

  # Not needed on workers (erosivity is looked up from 'all.fields.erosivity'
  # instead) and unsafe to serialise as-is (SpatRaster objects don't survive
  # standard serialisation) - drop it so it isn't sent along with the rest of
  # the shared data below.
  r.erosivity.data <- NULL

  # terra objects cannot be sent across processes as live pointers - pack
  # 'v.fields' into a plain, serialisable representation first.
  v.fields.packed <- terra::wrap(v.fields.obs)

  # Send every piece of shared, read-only data to each worker exactly once,
  # before dispatching any field - so that each individual task only needs
  # to transmit a single field ID.
  parallel::clusterExport(
    cl,
    varlist = c(
      "v.fields.packed", "col.v.fields.id",
      "all.crop.info", "col.df.crops.id", "col.df.crops.type", "col.df.crops.surf",
      "all.fields.erosivity",
      "df.dictionary", "col.dictionary", "col.dictionary.is.ovwint", "col.dictionary.is.cov",
      "ref.Cfactor", "col.ref.Cfactor", "col.ref.Cfactor.val",
      "ref.pheno.data", "col.ref.pheno", "pheno.date.format",
      "path.to.new.pheno", "new.pheno.stage.codes", "ref.new.pheno.data", "col.new.pheno", "col.new.pheno.val",
      "ref.SLR.data", "col.SLR",
      "all.stages", "crop.stages", "cover.stages", "prep.stages", "pheno.skip.format",
      "save.dir", "round.digits", "digits.rel.dur", "digits.erosivity", "digits.Cfac",
      "year", "year.focus", "period.focus", "resolution",
      "has.management", "management.lookup", "management.default",
      "dots"
    ),
    envir = environment()
  )

  # Unwrap 'v.fields' once per worker (not once per field).
  parallel::clusterEvalQ(cl, { v.fields <- terra::unwrap(v.fields.packed); NULL })


  # ===========================================================================
  # ----- Per-field worker: computes every crop of ONE field -----
  # ===========================================================================

  process.one.field <- function(fid) {

    v.parcel <- fieldcoveR::get.parcel.polygon(
      parcel.id   = fid,
      v.parcels   = v.fields,
      v.id.column = col.v.fields.id,
      verbose     = FALSE
    )

    field.erosivity.values <- unlist(all.fields.erosivity[as.character(fid), ])

    # Management practice of this field: it describes the field, so it is
    # resolved once here rather than per crop. A field the list does not name
    # falls back on 'management.default'.
    field.management <- if (has.management) {
      m <- unname(management.lookup[as.character(fid)])
      if (is.null(m) || is.na(m)) { management.default } else { m }
    } else { NULL }

    idx <- which(all.crop.info[[col.df.crops.id]] == fid)
    f.crop.info <- all.crop.info[idx, ]

    field.cultivation <- vector("list", nrow(f.crop.info))
    field.errors <- list()

    for (k in seq_len(nrow(f.crop.info))) {

      target.crop <- unlist(f.crop.info[k, col.df.crops.type])
      target.surf <- unlist(f.crop.info[k, col.df.crops.surf])
      names(target.surf) <- col.df.crops.surf

      target.Cfac <- tryCatch(
        expr = {

          crop.info <- unlist(fieldcoveR::crop.finder(
            data    = df.dictionary,
            columns = col.dictionary,
            values  = target.crop[col.dictionary]
          ))

          SLR.values <- crop.info[col.SLR]

          do.call(fieldcoveR::compute.field.crop.Cfactor, c(
            list(
              year                     = year.focus,
              field.id                 = fid,
              v.parcel                 = v.parcel,
              target.crop              = target.crop,
              management               = field.management,
              period.focus             = period.focus,
              resolution               = resolution,
              df.dictionary            = df.dictionary,
              col.dictionary           = col.dictionary,
              col.dictionary.is.ovwint = col.dictionary.is.ovwint,
              col.dictionary.is.cov    = col.dictionary.is.cov,
              target.info              = crop.info,
              ref.Cfactor              = ref.Cfactor,
              col.ref.Cfactor          = col.ref.Cfactor,
              col.ref.Cfactor.val      = col.ref.Cfactor.val,
              ref.pheno.data           = ref.pheno.data,
              col.ref.pheno            = col.ref.pheno,
              pheno.date.format        = pheno.date.format,
              path.to.new.pheno        = path.to.new.pheno,
              new.pheno.stage.codes    = new.pheno.stage.codes,
              ref.new.pheno.data       = ref.new.pheno.data,
              col.new.pheno            = col.new.pheno,
              col.new.pheno.val        = col.new.pheno.val,
              ref.SLR.data             = ref.SLR.data,
              col.SLR                  = col.SLR,
              SLR.values               = SLR.values,
              erosivity.values         = field.erosivity.values,
              all.stages               = all.stages,
              crop.stages              = crop.stages,
              cover.stages             = cover.stages,
              prep.stages              = prep.stages,
              pheno.skip.format        = pheno.skip.format,
              save.dir                 = save.dir,
              round.digits             = round.digits,
              digits.rel.dur           = digits.rel.dur,
              digits.erosivity         = digits.erosivity,
              digits.Cfac              = digits.Cfac,
              verbose                  = FALSE,
              verbose.detailed         = FALSE,
              skip.validation          = TRUE
            ),
            dots
          ))
        },
        error = function(e) {

          field.errors[[length(field.errors) + 1]] <<- data.frame(
            field.id = fid,
            as.list(stats::setNames(target.crop, col.dictionary)),
            error.message = conditionMessage(e),
            stringsAsFactors = FALSE
          )

          c(
            "field.id"      = fid,
            "year"          = year,
            "year.focus"    = year.focus,
            "period.focus"  = period.focus,
            "resolution"    = resolution,
            "is.cover.crop" = NA,
            stats::setNames(target.crop, col.dictionary)
          )
        }
      )

      field.cultivation[[k]] <- base::append(
        target.Cfac,
        target.surf,
        after = which(names(target.Cfac) == "is.cover.crop")
      )
    }

    list(cultivation = field.cultivation, errors = field.errors)
  }

  # Detach from this call's local frame: the worker function must not close
  # over 'compute.fields.Cfactor.parallel()'s own environment (which holds
  # all the large objects above) - otherwise sending it to workers would
  # re-serialise that whole environment on every dispatch. All the free
  # variables it needs were already placed in each worker's global
  # environment via clusterExport(), above.
  environment(process.one.field) <- new.env(parent = globalenv())


  # ===========================================================================
  # ----- Run in parallel -----
  # ===========================================================================

  # A live per-task progress bar (e.g. via pbapply) requires polling workers
  # one task at a time, which for this workload has been observed to blow up
  # memory use while leaving CPU mostly idle. A plain static-dispatch
  # parallel::parLapply() (whole field list split once into one chunk per
  # worker) avoids that entirely - so progress is reported simply as a
  # start/finish message with total elapsed time, not a running bar.
  start.time.parallel <- Sys.time()

  message("Processing ", length(all.fids.obs), " field(s) in parallel across ", n.cores, " worker(s)...")


  field.results <- parallel::parLapply(cl = cl, X = all.fids.obs, fun = process.one.field)

  if (verbose) {
    elapsed <- as.numeric(difftime(Sys.time(), start.time.parallel, units = "secs"))
    message(
      "...done in ",
      sprintf("%02d:%02d:%02d", floor(elapsed / 3600), floor((elapsed %% 3600) / 60), round(elapsed %% 60))
    )
  }


  # ----- Flatten worker results back into the same shape as the sequential version -----

  all.field.cultivation <- unlist(lapply(field.results, `[[`, "cultivation"), recursive = FALSE)
  crop.errors <- unlist(lapply(field.results, `[[`, "errors"), recursive = FALSE)

  n.crops <- length(all.field.cultivation)


  # ----- Report field-crop combinations that failed to compute -----

  if (length(crop.errors) > 0) {

    crop.errors <- do.call(rbind, crop.errors)
    row.names(crop.errors) <- NULL

    warning(
      "C-factor computation failed for ", nrow(crop.errors), " field-crop combination(s):\n",
      paste0('     > field "', crop.errors$field.id, '"', collapse = "\n"), "\n",
      "NA values were returned for these combinations (see '$crops.errors' for details)."
    )

  } else {
    crop.errors <- data.frame()
  }


  # Standardize columns
  all.columns <- unique(unlist(lapply(all.field.cultivation, names)))

  date.pattern <- fieldcoveR::generate.date.patterns(
    year       = year,
    resolution = resolution,
    sep        = "-",
    verbose    = FALSE
  )

  if (use.expected.cols) {
    expected.cols <- c(
      # 'compute.crop.Cfactor()' writes the practice under the fixed name
      # "management"; it is renamed to 'col.management' after the binding.
      "field.id", "year", "year.focus", "period.focus", "resolution", "is.cover.crop", if (has.management) { "management" }, col.df.crops.surf, col.dictionary, col.ref.Cfactor, col.ref.pheno, "Cultiv.year",
      paste0("Date.new_", c(stage.start, stage.end, cover.stages[length(cover.stages)])), col.dictionary.is.ovwint, paste0("Date.ref_", all.stages), paste0("Rel.dur_", all.stages),
      "Cultiv.dur.obs_days", paste0("Dur.obs_", all.stages, "_days"), paste0("Date.obs_", all.stages),
      paste0("SLR_", date.pattern), paste0("Ero_", date.pattern), paste0("REI_", date.pattern),
      paste0("Cfac.", resolution, "_", date.pattern), paste0("Cfac.annual_", year)
    )

    missing.exp.cols <- setdiff(expected.cols, all.columns)
    if (length(missing.exp.cols) > 0) {
      warning("\nExpected columns missing from results:\n   ", paste(missing.exp.cols, collapse = ", "))
    }
    unexpected.cols <- setdiff(all.columns, expected.cols)
    if (length(unexpected.cols) > 0) {
      warning("\nSome unexpected columns were in results:\n   ", paste(unexpected.cols, collapse = ", "))
    }

    all.columns <- union(expected.cols, all.columns)
  }

  for (i in seq_along(all.field.cultivation)) {

    missing.cols <- setdiff(all.columns, names(all.field.cultivation[[i]]))

    if (length(missing.cols) > 0) {
      all.field.cultivation[[i]][missing.cols] <- NA
    }

    all.field.cultivation[[i]] <- all.field.cultivation[[i]][all.columns]
  }


  if (length(missing.ids) > 0) {

    missing.rows <- lapply(missing.ids, function(fid) {
      row <- as.list(rep(NA, length(all.columns)))
      names(row) <- all.columns
      row[["field.id"]] <- fid
      row[["year"]] <- year
      row[["year.focus"]] <- year.focus
      row[["period.focus"]] <- period.focus
      row[["resolution"]] <- resolution
      return(as.data.frame(row, stringsAsFactors = FALSE))
    })

    all.field.cultivation <- c(all.field.cultivation, missing.rows)
  }

  df.field.cultivation <- as.data.frame(do.call(rbind, all.field.cultivation))
  row.names(df.field.cultivation) <- NULL

  # ----- Management practice -----

  # The practice now travels with each crop row from 'compute.crop.Cfactor()',
  # so nothing has to be injected here. The column is only renamed, from the
  # fixed name that function writes to whatever 'col.management' asks for.
  if (has.management && "management" %in% names(df.field.cultivation) && col.management != "management") {
    names(df.field.cultivation)[names(df.field.cultivation) == "management"] <- col.management
  }


  # ----- Calculate relative C factors -----

  df.field.cultivation.rel <- fieldcoveR::relative.crop.Cfactor(
    df.field.cultivation = df.field.cultivation,
    resolution           = resolution,
    col.df.crops.type    = col.df.crops.type,
    col.ref.Cfactor      = col.ref.Cfactor,
    col.df.crops.surf    = col.df.crops.surf,
    col.management       = col.management.eff,
    digits.rel.dur       = digits.rel.dur,
    digits.Cfac          = digits.Cfac
  )

  df.field.cultivation.rel.simp <- fieldcoveR::simplify.fields.Cfactor(
    df.field.cultivation.rel = df.field.cultivation.rel,
    resolution               = resolution,
    col.df.crops.type        = col.df.crops.type,
    col.ref.Cfactor          = col.ref.Cfactor,
    col.df.crops.surf        = col.df.crops.surf,
    col.management           = col.management.eff,
    missing.ids              = missing.ids
  )

  # ----- save -----

  base.name <- paste("Cfactor", year, period.focus, sep = "_")
  if (!missing(note)) {
    base.name <- paste(base.name, note, sep = "_")
  }

  file.suffixes <- c("crops", "crops-surf-rel", "fields")
  data.objects  <- list(df.field.cultivation, df.field.cultivation.rel, df.field.cultivation.rel.simp)

  if (save.result) {
    mapply(
      function(suffix, data) {
        utils::write.csv(
          x = data,
          file = file.path(save.dir, paste0(base.name, "_", suffix, ".csv")),
          row.names = FALSE,
          na = fileNA,
          fileEncoding = fileEncoding
        )
      },
      file.suffixes,
      data.objects
    )
  }

  # Return
  if (!return.result) {
    to.return <- invisible(NULL)
  } else {
    to.return <- list(
      "crops"            = df.field.cultivation,
      "crops.relative"   = df.field.cultivation.rel,
      "field.simplified" = df.field.cultivation.rel.simp,
      "missing.ids"      = missing.ids,
      "crops.errors"     = crop.errors
    )
  }

  total.elapsed <- as.numeric(difftime(Sys.time(), t.start, units = "secs"))
  message(
    "\nTotal processing time: ",
    sprintf("%02d:%02d:%02d", floor(total.elapsed / 3600), floor((total.elapsed %% 3600) / 60), round(total.elapsed %% 60))
  )

  return(to.return)
}
