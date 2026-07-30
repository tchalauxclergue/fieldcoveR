#' Compute C-Factor for Multiple Fields, Merging the Harvest and Preparation Periods (Parallel Version)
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
#' @param year,resolution,v.fields,col.v.fields.id,df.fields.crops,col.df.crops.id,col.df.crops.type,col.df.crops.surf,transition.val,digits.Cfac,save.dir,note,save.result,save.intermediate,return.result,fileNA,fileEncoding,verbose,verbose.detailed
#'   Same as in \code{\link{compute.fields.Cfactor.rotation}}.
#' @param n.cores Integer. Number of parallel worker processes, passed to
#'   both \code{\link{compute.fields.Cfactor.parallel}} calls (default
#'   \code{max(1, parallel::detectCores() - 1)}).
#' @param ... Additional arguments passed identically to both
#'   \code{\link{compute.fields.Cfactor.parallel}} calls (e.g.
#'   \code{df.dictionary}, \code{col.dictionary}, \code{ref.Cfactor},
#'   \code{ref.pheno.data}, \code{ref.SLR.data}, \code{path.erosivity.data},
#'   phenological stage settings, rounding digits, etc.).
#'
#' @return Same structure as \code{\link{compute.fields.Cfactor.rotation}}: a
#'   list with \code{field.simplified}, \code{harvest} and \code{preparation}
#'   (or \code{invisible(NULL)} if \code{return.result = FALSE}).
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
    # Polygons information
    v.fields,
    col.v.fields.id,
    # Crop information
    df.fields.crops,
    col.df.crops.id,
    col.df.crops.type,
    col.df.crops.surf,
    # Dictionary
    df.dictionary,
    col.dictionary,
    col.dictionary.is.ovwint = "Overwintering",
    col.dictionary.is.cov    = "is_cover_crop",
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
    # Periods merging
    transition.val           = 0,
    digits.Cfac              = 2,
    # arguments settings
    stage.start              = "SB",
    stage.end                = "H",
    all.stages               = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    crop.stages              = c("SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    cover.stages             = c("SB", "P10PrC", "P50PrC", "P75PrC"),
    prep.stages              = c("F"),
    pheno.skip.format        = "n.r.",
    round.digits             = 2,
    digits.field.surf        = 2,
    digits.erosivity         = 0,
    digits.rel.dur           = 4,
    r.file.format            = ".tif",
    # Output
    save.dir,
    note,
    save.result              = TRUE,
    save.intermediate        = FALSE,
    return.result            = TRUE,
    fileNA                   = "NA",
    fileEncoding             = "",
    verbose                  = TRUE,
    verbose.detailed         = FALSE,
    # Parallel-specific
    n.cores                  = max(1, parallel::detectCores() - 1),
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

  res.harvest <- CoveR::compute.fields.Cfactor.parallel(
    year                     = year,
    period.focus             = "harvest",
    resolution               = resolution,
    # Polygons information
    v.fields                 = v.fields[[key.year]],
    col.v.fields.id          = col.v.fields.id,
    # Crop information
    df.fields.crops          = df.fields.crops[[key.year]],
    col.df.crops.id          = col.df.crops.id,
    col.df.crops.type        = col.df.crops.type,
    col.df.crops.surf        = col.df.crops.surf,
    # Dictionary
    df.dictionary            = df.dictionary,
    col.dictionary           = col.dictionary,
    col.dictionary.is.ovwint = col.dictionary.is.ovwint,
    col.dictionary.is.cov    = col.dictionary.is.cov,
    # reference annual C factor
    ref.Cfactor              = ref.Cfactor,
    col.ref.Cfactor          = col.ref.Cfactor,
    col.ref.Cfactor.val      = col.ref.Cfactor.val,
    # Phenology
    ref.pheno.data           = ref.pheno.data,
    col.ref.pheno            = col.ref.pheno,
    pheno.date.format        = pheno.date.format,
    # New phenology
    path.to.new.pheno        = path.to.new.pheno,
    new.pheno.stage.codes    = new.pheno.stage.codes,
    ref.new.pheno.data       = ref.new.pheno.data,
    col.new.pheno            = col.new.pheno,
    col.new.pheno.val        = col.new.pheno.val,
    # Soil loss ratio
    ref.SLR.data             = ref.SLR.data,
    col.SLR                  = col.SLR,
    # Erosivity
    path.erosivity.data      = path.erosivity.data,
    r.erosivity.data         = r.erosivity.data,
    resolution.erosivity     = resolution.erosivity,
    # Phenological stages
    stage.start              = stage.start,
    stage.end                = stage.end,
    all.stages               = all.stages,
    crop.stages              = crop.stages,
    cover.stages             = cover.stages,
    prep.stages              = prep.stages,
    pheno.skip.format        = pheno.skip.format,
    round.digits             = round.digits,
    digits.field.surf        = digits.field.surf,
    digits.erosivity         = digits.erosivity,
    digits.rel.dur           = digits.rel.dur,
    digits.Cfac              = digits.Cfac,
    r.file.format            = r.file.format, # erosivity and phenology
    save.dir                 = save.dir,
    note                     = note.harvest,
    save.result              = save.intermediate,
    return.result            = TRUE,
    fileNA                   = fileNA,
    fileEncoding             = fileEncoding,
    verbose                  = FALSE,
    verbose.detailed         = FALSE,
    use.expected.cols        = use.expected.cols,
    # Parallel-specific
    n.cores                  = n.cores,
    ...
  )

  # ===========================================================================
  # ----- Preparation run: crop declared for 'year + 1', its preparation
  # ----- phase (sowing/tillage happening at the end of 'year') -----
  # ===========================================================================

  if (verbose) message("\n=== [PREPARATION] Computing C-factor for ", year.next, " (preparation focus, anchored to ", year, ", parallel) ===")

  res.preparation <- CoveR::compute.fields.Cfactor.parallel(
    year                     = year,
    period.focus             = "preparation",
    resolution               = resolution,
    # Polygons information
    v.fields                 = v.fields[[key.year.next]],
    col.v.fields.id          = col.v.fields.id,
    # Crop information
    df.fields.crops          = df.fields.crops[[key.year.next]],
    col.df.crops.id          = col.df.crops.id,
    col.df.crops.type        = col.df.crops.type,
    col.df.crops.surf        = col.df.crops.surf,
    # Dictionary
    df.dictionary            = df.dictionary,
    col.dictionary           = col.dictionary,
    col.dictionary.is.ovwint = col.dictionary.is.ovwint,
    col.dictionary.is.cov    = col.dictionary.is.cov,
    # reference annual C factor
    ref.Cfactor              = ref.Cfactor,
    col.ref.Cfactor          = col.ref.Cfactor,
    col.ref.Cfactor.val      = col.ref.Cfactor.val,
    # Phenology
    ref.pheno.data           = ref.pheno.data,
    col.ref.pheno            = col.ref.pheno,
    pheno.date.format        = pheno.date.format,
    # New phenology
    path.to.new.pheno        = path.to.new.pheno,
    new.pheno.stage.codes    = new.pheno.stage.codes,
    ref.new.pheno.data       = ref.new.pheno.data,
    col.new.pheno            = col.new.pheno,
    col.new.pheno.val        = col.new.pheno.val,
    # Soil loss ratio
    ref.SLR.data             = ref.SLR.data,
    col.SLR                  = col.SLR,
    # Erosivity
    path.erosivity.data      = path.erosivity.data,
    r.erosivity.data         = r.erosivity.data,
    resolution.erosivity     = resolution.erosivity,
    # Phenological stages
    stage.start              = stage.start,
    stage.end                = stage.end,
    all.stages               = all.stages,
    crop.stages              = crop.stages,
    cover.stages             = cover.stages,
    prep.stages              = prep.stages,
    pheno.skip.format        = pheno.skip.format,
    round.digits             = round.digits,
    digits.field.surf        = digits.field.surf,
    digits.erosivity         = digits.erosivity,
    digits.rel.dur           = digits.rel.dur,
    digits.Cfac              = digits.Cfac,
    r.file.format            = r.file.format, # erosivity and phenology
    save.dir                 = save.dir,
    note                     = note.preparation,
    save.result              = save.intermediate,
    return.result            = TRUE,
    fileNA                   = fileNA,
    fileEncoding             = fileEncoding,
    verbose                  = FALSE,
    verbose.detailed         = FALSE,
    use.expected.cols        = use.expected.cols,
    # Parallel-specific
    n.cores                  = n.cores,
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

  field.simplified <- CoveR::periods.merger(
    df               = list(res.harvest$field.simplified, res.preparation$field.simplified),
    field.id         = "field.id",
    col.values       = cols.rel.cfac,
    col.value.annual = col.value.annual,
    col.period.focus = "period.focus",
    periods          = c("harvest", "preparation"),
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
