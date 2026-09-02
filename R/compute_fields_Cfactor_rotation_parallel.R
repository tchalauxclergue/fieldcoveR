#' Compute C-factor for multiple fields, merging the harvest and preparation periods (parallel version)
#'
#' @description
#' Parallel counterpart of \code{\link{compute.fields.Cfactor.rotation}}:
#' same "harvest" + "preparation" + merge workflow, but each of the two runs
#' is computed via \code{\link{compute.fields.Cfactor.parallel}} instead of
#' the sequential \code{\link{compute.fields.Cfactor}}. The two runs are
#' still executed one after another (not concurrently) - each one internally
#' parallelises across fields/crops (and erosivity periods) using its own
#' cluster.
#'
#' @details
#' See \code{\link{compute.fields.Cfactor.rotation}} for the full description
#' of the harvest/preparation/merge logic, missing-data handling and column
#' naming - they are identical here.
#'
#' \strong{Reference data.} Everything the C-factor calculation itself needs is
#' passed through \code{...}, identically to both runs. The following must be
#' supplied:
#' \itemize{
#'   \item \code{df.dictionary} and \code{col.dictionary} - crop dictionary;
#'   \item \code{ref.pheno.data} and \code{col.ref.pheno} - reference
#'     phenological stage dates;
#'   \item \code{ref.SLR.data} and \code{col.SLR} - reference Soil Loss Ratios;
#'   \item \code{ref.Cfactor} and \code{col.ref.Cfactor} - reference annual
#'     C-factors, used as a fallback for crops with no phenological data
#'     (e.g. grassland, fallow, cover crops);
#'   \item an erosivity source: \code{path.erosivity.data}, or a pre-loaded
#'     \code{r.erosivity.data}.
#' }
#' The observed-phenology arguments (\code{path.to.new.pheno},
#' \code{new.pheno.stage.codes}, \code{ref.new.pheno.data},
#' \code{col.new.pheno}, \code{col.new.pheno.val}) refine the reference
#' phenology with spatially explicit dates and are currently expected as well.
#' The \code{...} arguments below are documented from
#' \code{\link{compute.fields.Cfactor}}; they are accepted identically by
#' \code{\link{compute.fields.Cfactor.parallel}}.
#'
#' @param year,resolution,v.fields,col.v.fields.id,df.fields.crops,col.df.crops.id,col.df.crops.type,col.df.crops.surf,transition.val,col.main,digits.Cfac,save.dir,note,save.result,save.intermediate,return.result,fileNA,fileEncoding,verbose,verbose.detailed
#'   Same as in \code{\link{compute.fields.Cfactor.rotation}}.
#' @param n.cores Integer. Number of parallel worker processes, passed to
#'   both \code{\link{compute.fields.Cfactor.parallel}} calls (default
#'   \code{max(1, parallel::detectCores() - 1)}).
#' @inheritDotParams compute.fields.Cfactor -year -period.focus -resolution -v.fields -col.v.fields.id -df.fields.crops -col.df.crops.id -col.df.crops.type -col.df.crops.surf -digits.Cfac -save.dir -note -save.result -return.result -fileNA -fileEncoding -verbose -verbose.detailed
#'
#' @return Same structure as \code{\link{compute.fields.Cfactor.rotation}}: a
#'   list with \code{field.simplified}, \code{harvest} and \code{preparation}
#'   (or \code{invisible(NULL)} if \code{return.result = FALSE}).
#'   \code{field.simplified} names both crops of the rotation: \code{main.*}
#'   for the crop harvested during \code{year}, \code{main.following.*} for
#'   the one prepared at the end of it.
#'
#' @seealso \code{\link{compute.fields.Cfactor.rotation}},
#'   \code{\link{compute.fields.Cfactor.parallel}}, \code{\link{periods.merger}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.fields.Cfactor.rotation.parallel <- function(
    year,
    resolution,
    # Polygons information (named list: as.character(year), as.character(year + 1))
    v.fields,
    col.v.fields.id,
    # Crop information (named list: as.character(year), as.character(year + 1))
    df.fields.crops,
    col.df.crops.id,
    col.df.crops.type,
    col.df.crops.surf,
    # Periods merging
    transition.val    = 0,
    col.main          = NULL,
    digits.Cfac       = 2,
    # Output
    save.dir,
    note,
    save.result       = TRUE,
    save.intermediate = FALSE,
    return.result     = TRUE,
    fileNA            = "NA",
    fileEncoding      = "",
    verbose           = TRUE,
    verbose.detailed  = FALSE,
    # Parallel-specific
    n.cores           = max(1, parallel::detectCores() - 1),
    ...
) {

  t.start <- Sys.time()

  resolution <- match.arg(resolution, choices = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"))

  if (missing(save.dir)) {
    save.dir <- getwd()
  } else if (!dir.exists(save.dir)) {
    stop("'save.dir' do not exists")
  }

  year.next     <- year + 1L
  key.year      <- as.character(year)
  key.year.next <- as.character(year.next)

  # ----- Validate the labelled lists -----

  if (!is.list(v.fields) || is.data.frame(v.fields)) {
    stop("'v.fields' must be a named list with elements '", key.year, "' and '", key.year.next, "', not a single object.")
  }
  if (!all(c(key.year, key.year.next) %in% names(v.fields))) {
    stop("'v.fields' must be a named list with elements '", key.year, "' and '", key.year.next, "'. Found names: ", paste(names(v.fields), collapse = ", "))
  }

  if (!is.list(df.fields.crops) || is.data.frame(df.fields.crops)) {
    stop("'df.fields.crops' must be a named list with elements '", key.year, "' and '", key.year.next, "', not a single object.")
  }
  if (!all(c(key.year, key.year.next) %in% names(df.fields.crops))) {
    stop("'df.fields.crops' must be a named list with elements '", key.year, "' and '", key.year.next, "'. Found names: ", paste(names(df.fields.crops), collapse = ", "))
  }


  note.harvest     <- if (!missing(note)) paste0(note, "_harvest")     else "harvest"
  note.preparation <- if (!missing(note)) paste0(note, "_preparation") else "preparation"

  # ===========================================================================
  # ----- Harvest run: crop declared for 'year', its own harvest cycle -----
  # ===========================================================================

  if (verbose) message("\n=== [HARVEST] Computing C-factor for ", year, " (harvest focus, parallel) ===")

  res.harvest <- fieldcoveR::compute.fields.Cfactor.parallel(
    year                = year,
    period.focus        = "harvest",
    resolution          = resolution,
    v.fields            = v.fields[[key.year]],
    col.v.fields.id     = col.v.fields.id,
    df.fields.crops     = df.fields.crops[[key.year]],
    col.df.crops.id     = col.df.crops.id,
    col.df.crops.type   = col.df.crops.type,
    col.df.crops.surf   = col.df.crops.surf,
    digits.Cfac         = digits.Cfac,
    save.dir            = save.dir,
    note                = note.harvest,
    save.result         = save.intermediate,
    return.result       = TRUE,
    fileNA              = fileNA,
    fileEncoding        = fileEncoding,
    verbose             = FALSE,
    verbose.detailed    = verbose.detailed,
    n.cores             = n.cores,
    ...
  )

  # ===========================================================================
  # ----- Preparation run: crop declared for 'year + 1', its preparation
  # ----- phase (sowing/tillage happening at the end of 'year') -----
  # ===========================================================================

  if (verbose) message("\n=== [PREPARATION] Computing C-factor for ", year.next, " (preparation focus, anchored to ", year, ", parallel) ===")

  res.preparation <- fieldcoveR::compute.fields.Cfactor.parallel(
    year                = year,
    period.focus        = "preparation",
    resolution          = resolution,
    v.fields            = v.fields[[key.year.next]],
    col.v.fields.id     = col.v.fields.id,
    df.fields.crops     = df.fields.crops[[key.year.next]],
    col.df.crops.id     = col.df.crops.id,
    col.df.crops.type   = col.df.crops.type,
    col.df.crops.surf   = col.df.crops.surf,
    digits.Cfac         = digits.Cfac,
    save.dir            = save.dir,
    note                = note.preparation,
    save.result         = save.intermediate,
    return.result       = TRUE,
    fileNA              = fileNA,
    fileEncoding        = fileEncoding,
    verbose             = FALSE,
    verbose.detailed    = verbose.detailed,
    n.cores             = n.cores,
    ...
  )


  # ===========================================================================
  # ----- Merge the two periods per field -----
  # ===========================================================================

  if (verbose) message("\n=== [MERGE] Combining 'harvest' and 'preparation' periods per field ===")

  all.cols         <- colnames(res.harvest$field.simplified)
  cols.rel.cfac    <- all.cols[grepl(paste0("^rel\\.Cfac\\.", resolution, "_"), all.cols)]
  col.value.annual <- all.cols[grepl("^rel\\.Cfac\\.annual_", all.cols)]

  if (length(cols.rel.cfac) == 0 || length(col.value.annual) != 1) {
    stop("Could not identify the resolution-wise/annual relative C-factor columns to merge in '$field.simplified' - check 'resolution' and 'year'.")
  }

  # 'periods.merger()' copies every 'main.*' column of the preparation run
  # next to the harvest one as 'main.following.*', to name the crop that
  # follows. The management practice is an attribute of the FIELD, not of the
  # crop, and is therefore identical in both runs: a
  # 'main.following.management' would only repeat it, so it is left out of the
  # copy.
  if (is.null(col.main)) {
    col.main <- grep("^main\\.", names(res.harvest$field.simplified), value = TRUE)
  }
  dots <- list(...)
  if (!is.null(dots$fields.management)) {
    col.management <- if (is.null(dots$col.management)) { "management" } else { dots$col.management }
    col.main       <- setdiff(col.main, paste0("main.", col.management))
  }

  field.simplified <- fieldcoveR::periods.merger(
    df               = list(res.harvest$field.simplified, res.preparation$field.simplified),
    field.id         = "field.id",
    col.values       = cols.rel.cfac,
    col.value.annual = col.value.annual,
    col.period.focus = "period.focus",
    periods          = c("harvest", "preparation"),
    col.main         = col.main,
    transition.val   = transition.val,
    digits.Cfac      = digits.Cfac,
    save.dir         = save.dir,
    note             = note,
    year             = year,
    return.result    = TRUE,
    fileNA           = fileNA,
    fileEncoding     = fileEncoding
  )

  # ----- Return -----

  if (!return.result) {
    to.return <- list(
      "merged"      = field.simplified,
      "harvest"     = res.harvest,
      "preparation" = res.preparation
    )
  } else {
    to.return <- invisible(NULL)
  }

  total.elapsed <- as.numeric(difftime(Sys.time(), t.start, units = "secs"))
  message(
    "\nTotal processing time: ",
    sprintf("%02d:%02d:%02d", floor(total.elapsed / 3600), floor((total.elapsed %% 3600) / 60), round(total.elapsed %% 60))
  )

  return(to.return)
}
