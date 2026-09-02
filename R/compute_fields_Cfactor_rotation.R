#' Compute C-factor for multiple fields, merging the harvest and preparation periods
#'
#' @description
#' For crop rotations involving an overwintering crop (e.g. maize harvested in
#' year \code{year}, followed by winter wheat sown that same autumn and
#' harvested in \code{year + 1}), a single calendar year's soil cover is
#' shaped by two different crops: the outgoing crop's growth/harvest (the
#' \code{"harvest"}-focused run) and the incoming crop's soil
#' preparation/sowing (the \code{"preparation"}-focused run, anchored to
#' \code{year + 1}'s crop but describing what happens at the end of
#' \code{year}). This function runs \code{\link{compute.fields.Cfactor}}
#' once for each period, then merges the two \code{$field.simplified} results
#' per field via \code{\link{periods.merger}}.
#'
#' @details
#' The \code{"harvest"} run uses \code{v.fields}/\code{df.fields.crops} for
#' \code{year} (the crop(s) declared as grown in \code{year}). The
#' \code{"preparation"} run uses \code{v.fields}/\code{df.fields.crops} for
#' \code{year + 1} (the crop(s) declared as grown - i.e. harvested - in
#' \code{year + 1}), since it is that crop's early cycle that falls inside
#' \code{year}. Both runs are called with the same \code{year} argument -
#' \code{compute.fields.Cfactor()} shifts the calendar internally for
#' \code{period.focus = "preparation"} - so their monthly/period column names
#' line up for merging.
#'
#' \strong{Reference data.} Everything the C-factor calculation itself needs is
#' passed through \code{...}, identically to both runs (the same dictionary,
#' phenology, SLR, C-factor and erosivity references apply to the outgoing and
#' the incoming crop). The following must be supplied:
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
#' See \code{\link{compute.fields.Cfactor}} for each argument in detail.
#'
#' @param year Numeric. The calendar year to compute the merged C-factor for.
#' @param resolution Character. Temporal resolution for the C-factor output,
#'   one of \code{"day"}, \code{"week"}, \code{"2-week"}, \code{"month"},
#'   \code{"2-month"}, \code{"3-month"}, \code{"4-month"}, \code{"6-month"},
#'   \code{"year"}.
#' @param v.fields Named list of two elements, named \code{as.character(year)}
#'   and \code{as.character(year + 1)}: the field polygons (as accepted by
#'   \code{\link{compute.fields.Cfactor}}) to use for the \code{"harvest"} and
#'   \code{"preparation"} runs respectively.
#' @param col.v.fields.id Character. Column name identifying fields, common to
#'   both elements of \code{v.fields}.
#' @param df.fields.crops Named list of two elements, named
#'   \code{as.character(year)} and \code{as.character(year + 1)}: the crop
#'   information (as accepted by \code{\link{compute.fields.Cfactor}}) to use
#'   for the \code{"harvest"} and \code{"preparation"} runs respectively.
#' @param col.df.crops.id Character. Column name for the field identifier,
#'   common to both elements of \code{df.fields.crops}.
#' @param col.df.crops.type Character vector. Column name(s) identifying the
#'   crop, common to both elements of \code{df.fields.crops}.
#' @param col.df.crops.surf Character. Column name for cultivated surface
#'   area, common to both elements of \code{df.fields.crops}.
#' @param transition.val Numeric. Passed to \code{\link{periods.merger}}
#'   (default \code{0}).
#' @param col.main Character vector or \code{NULL}. Passed to
#'   \code{\link{periods.merger}}: the columns describing the dominant crop
#'   that are copied from the \code{"preparation"} run into
#'   \code{main.following.*}. If \code{NULL} (default), the \code{main.*}
#'   columns produced by \code{\link{simplify.fields.Cfactor}} are detected
#'   automatically.
#' @param digits.Cfac Integer. Decimal places for C-factor outputs, passed to
#'   both \code{compute.fields.Cfactor()} runs (default \code{2}).
#' @param save.dir Character. Directory to save the merged output CSV (and
#'   the intermediate runs, if \code{save.intermediate = TRUE}) to. Defaults
#'   to \code{getwd()} if missing.
#' @param note Character. Optional suffix appended to output filenames.
#' @param save.result Logical. If \code{TRUE} (default), saves the merged
#'   \code{field.simplified} to a CSV file in \code{save.dir}.
#' @param save.intermediate Logical. If \code{TRUE}, also saves the raw
#'   \code{"harvest"} and \code{"preparation"} runs' results to CSV (default
#'   \code{FALSE}).
#' @param return.result Logical. If \code{TRUE} (default), returns results as
#'   a list; if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character. String to use for missing values in output CSVs
#'   (default \code{"NA"}).
#' @param fileEncoding Character. Encoding for CSV output.
#' @param verbose Logical. If \code{TRUE} (default), prints progress messages
#'   for each of the three steps (harvest, preparation, merge).
#' @param verbose.detailed Logical. If \code{TRUE}, prints detailed
#'   diagnostic information (default \code{FALSE}).
#' @inheritDotParams compute.fields.Cfactor -year -period.focus -resolution -v.fields -col.v.fields.id -df.fields.crops -col.df.crops.id -col.df.crops.type -col.df.crops.surf -digits.Cfac -save.dir -note -save.result -return.result -fileNA -fileEncoding -verbose -verbose.detailed
#'
#' @return
#'   If \code{return.result = TRUE}, a list with:
#'   \itemize{
#'     \item \code{field.simplified}: data.frame. The merged, field-level
#'       C-factor for \code{year} (one row per field). Its \code{main.*}
#'       columns describe the crop harvested during \code{year}, and the
#'       \code{main.following.*} columns added by
#'       \code{\link{periods.merger}} the crop prepared at the end of it -
#'       so both crops of the rotation are named.
#'     \item \code{harvest}: the full result list from the \code{"harvest"}
#'       \code{compute.fields.Cfactor()} run.
#'     \item \code{preparation}: the full result list from the
#'       \code{"preparation"} \code{compute.fields.Cfactor()} run.
#'   }
#'   If \code{return.result = FALSE}, invisibly returns \code{NULL} (the
#'   merged result is still saved to disk if \code{save.result = TRUE}).
#'
#' @seealso \code{\link{compute.fields.Cfactor}}, \code{\link{periods.merger}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.fields.Cfactor.rotation <- function(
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
    ...
) {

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

  if (verbose) message("\n=== [HARVEST] Computing C-factor for ", year, " (harvest focus) ===")

  res.harvest <- fieldcoveR::compute.fields.Cfactor(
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
    verbose             = verbose,
    verbose.detailed    = verbose.detailed,
    ...
  )

  # ===========================================================================
  # ----- Preparation run: crop declared for 'year + 1', its preparation
  # ----- phase (sowing/tillage happening at the end of 'year') -----
  # ===========================================================================

  if (verbose) message("\n=== [PREPARATION] Computing C-factor for ", year.next, " (preparation focus, anchored to ", year, ") ===")

  res.preparation <- fieldcoveR::compute.fields.Cfactor(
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
    verbose             = verbose,
    verbose.detailed    = verbose.detailed,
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
    save.result      = save.intermediate,
    return.result    = TRUE,
    fileNA           = fileNA,
    fileEncoding     = fileEncoding
  )


  # ----- Save -----

  if (save.result) {
    base.name <- paste("Cfactor", year, "rotation", sep = "_")
    if (!missing(note)) {
      base.name <- paste(base.name, note, sep = "_")
    }

    utils::write.csv(
      x            = field.simplified,
      file         = file.path(save.dir, paste0(base.name, "_fields.csv")),
      row.names    = FALSE,
      na           = fileNA,
      fileEncoding = fileEncoding
    )
  }


  # ----- Return -----

  if (!return.result) {
    return(invisible(NULL))
  }

  list(
    "field.simplified" = field.simplified,
    "harvest"          = res.harvest,
    "preparation"      = res.preparation
  )
}
