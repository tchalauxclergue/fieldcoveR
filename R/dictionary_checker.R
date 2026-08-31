#' Check a crop dictionary for errors and dead-end combinations
#'
#' @description
#' Audits \code{df.dictionary} for problems that would otherwise only surface
#' later, deep inside \code{\link{compute.field.crop.Cfactor}}/
#' \code{\link{compute.crop.Cfactor}}: duplicated crop keys and rows matching
#' more than once in a reference table (both fatal in \code{\link{crop.finder}},
#' which requires a single matching row), missing/NA status flags, and crops
#' that would silently produce \code{NA} results (no phenological data and no
#' reference C-factor fallback). Reference-table arguments are optional: only
#' the checks whose reference table is supplied are run, so the function can
#' be used progressively while the dictionary is still being filled in.
#'
#' @details
#' Checks performed:
#' \itemize{
#'   \item \strong{Structural} (always run): NA/empty values in
#'     \code{col.dictionary}; duplicated \code{col.dictionary} combinations
#'     (would make \code{crop.finder} match more than one row); NA values in
#'     \code{col.dictionary.is.cov}/\code{col.dictionary.is.ovwint} (silently
#'     treated as \code{FALSE} downstream).
#'   \item \strong{Phenology} (if \code{ref.pheno.data}/\code{col.ref.pheno}
#'     supplied): flags dictionary rows matching more than one row in
#'     \code{ref.pheno.data}.
#'   \item \strong{Reference C-factor} (if \code{ref.Cfactor}/
#'     \code{col.ref.Cfactor} supplied): same, for \code{ref.Cfactor}.
#'   \item \strong{Empty result} (if both of the above supplied): flags
#'     non-cover-crop rows with neither a phenology nor a reference C-factor
#'     match - these silently return \code{NA} rather than erroring.
#'   \item \strong{Soil loss ratio} (if \code{ref.SLR.data}/\code{col.SLR}
#'     supplied): flags rows with zero or more than one match in
#'     \code{ref.SLR.data}, for crops where a match is actually required (any
#'     crop with phenological data, plus cover crops even without it). This is
#'     the check most worth running, since a missing SLR match is a hard
#'     \code{stop()} in \code{\link{compute.crop.Cfactor}} (not a silent
#'     \code{NA}).
#' }
#'
#' @param df.dictionary data.frame. The crop dictionary to check.
#' @param col.dictionary Character vector. Column name(s) in
#'   \code{df.dictionary} identifying a crop (its key).
#' @param col.dictionary.is.cov Character. Column in \code{df.dictionary}
#'   giving cover-crop status (default \code{"is.cover.crop"}). Skipped if not
#'   present in \code{df.dictionary}.
#' @param col.dictionary.is.ovwint Character. Column in \code{df.dictionary}
#'   giving overwintering status (default \code{"is.overwintering"}). Skipped if
#'   not present in \code{df.dictionary}.
#' @param ref.pheno.data Optional data.frame of reference phenological stage
#'   dates. If supplied (with \code{col.ref.pheno}), enables the phenology
#'   and empty-result checks.
#' @param col.ref.pheno Character vector. Column name(s) in
#'   \code{df.dictionary} used to match \code{ref.pheno.data} (as in
#'   \code{\link{compute.field.crop.Cfactor}}).
#' @param ref.Cfactor Optional data.frame of reference annual C-factor
#'   values. If supplied (with \code{col.ref.Cfactor}), enables the reference
#'   C-factor and empty-result checks.
#' @param col.ref.Cfactor Character. Column name in \code{df.dictionary} used
#'   to match \code{ref.Cfactor}.
#' @param ref.SLR.data Optional data.frame of reference soil loss ratio (SLR)
#'   values. If supplied (with \code{col.SLR}), enables the SLR check.
#' @param col.SLR Character vector. Column name(s) used to match
#'   \code{ref.SLR.data}. May include columns not present in
#'   \code{df.dictionary} (e.g. cultivation type, previous crop) as long as
#'   \code{SLR.extra.values} supplies them.
#' @param SLR.extra.values Optional named vector (one combination, applied to
#'   every dictionary row) or data.frame (one row per combination to test,
#'   e.g. every cultivation type in use) supplying values for any
#'   \code{col.SLR} entries not present in \code{df.dictionary}. Required if
#'   \code{col.SLR} includes such columns.
#' @param save.dir Character. Directory to save the output CSV file to. If
#'   missing, the result is not saved to disk.
#' @param note Character. Optional suffix appended to the output filename.
#' @param return.result Logical. If \code{TRUE} (default), returns the result
#'   as a data.frame; if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character string. The string to use for missing values in
#'   the data (default: \code{"NA"}).
#' @param fileEncoding Character string. If non-empty, declares the encoding
#'   to be used on a file (not a connection) so the character data can be
#'   re-encoded as they are written. See \code{\link[base]{file}}.
#'
#' @return A data.frame, one row per issue found (empty if none), with
#'   columns \code{row} (index in \code{df.dictionary}), \code{crop} (its
#'   \code{col.dictionary} key, for reference), \code{issue} (short code),
#'   \code{severity} (\code{"error"} for anything that would stop the
#'   computation, \code{"warning"} otherwise) and \code{message}.
#'
#' @examples
#' \dontrun{
#' issues <- dictionary.checker(
#'   df.dictionary        = df.dictionary,
#'   col.dictionary        = c("Nutzung_code", "Nutzung_besch"),
#'   ref.pheno.data        = ref.pheno.data,
#'   col.ref.pheno         = c("Group", "Category", "Crop"),
#'   ref.Cfactor           = ref.Cfactor,
#'   col.ref.Cfactor       = "Fruchtart",
#'   ref.SLR.data          = ref.SLR.data,
#'   col.SLR               = c("Group", "Cultivation_type", "Previous_crop"),
#'   SLR.extra.values      = data.frame(
#'     Cultivation_type = c("conventional", "conservation"),
#'     Previous_crop    = c("", "")
#'   ),
#'   save.dir              = "path/to/output"
#' )
#' }
#'
#' @seealso \code{\link{crop.finder}}, \code{\link{compute.field.crop.Cfactor}},
#'   \code{\link{compute.crop.Cfactor}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
dictionary.checker <- function(
    df.dictionary,
    col.dictionary,
    col.dictionary.is.cov    = "is.cover.crop",
    col.dictionary.is.ovwint = "is.overwintering",
    ref.pheno.data           = NULL,
    col.ref.pheno            = NULL,
    ref.Cfactor              = NULL,
    col.ref.Cfactor          = NULL,
    ref.SLR.data             = NULL,
    col.SLR                  = NULL,
    SLR.extra.values         = NULL,
    save.dir,
    note,
    return.result            = TRUE,
    fileNA                   = "NA",
    fileEncoding             = ""
) {

  # ----------- Input validation -----------

  if (is.character(df.dictionary)) {
    df.dictionary <- utils::read.csv(df.dictionary)
  } else if (!is.data.frame(df.dictionary)) {
    stop("'df.dictionary' must be a file path (character) or a data.frame")
  }

  missing.cols <- setdiff(col.dictionary, names(df.dictionary))
  if (length(missing.cols) > 0) {
    stop("The following 'col.dictionary' columns are not found in 'df.dictionary': ",
         paste(missing.cols, collapse = ", "))
  }

  df.dictionary <- as.data.frame(df.dictionary)
  n <- nrow(df.dictionary)

  issues.acc <- list()

  crop.label <- function(i) {
    paste(as.character(unlist(df.dictionary[i, col.dictionary])), collapse = " | ")
  }

  record <- function(row, issue, severity, message) {
    issues.acc[[length(issues.acc) + 1]] <<- data.frame(
      row      = row,
      crop     = crop.label(row),
      issue    = issue,
      severity = severity,
      message  = message,
      stringsAsFactors = FALSE
    )
  }

  # ----------- 1. Missing key values -----------

  for (col in col.dictionary) {
    na.rows <- which(is.na(df.dictionary[[col]]) | trimws(as.character(df.dictionary[[col]])) == "")
    for (i in na.rows) {
      record(i, "missing_key_value", "error",
             paste0("Column '", col, "' is NA/empty."))
    }
  }

  # ----------- 2. Duplicated crop keys -----------

  key <- do.call(paste, c(df.dictionary[col.dictionary], sep = ""))
  for (k in unique(key[duplicated(key)])) {
    dup.rows <- which(key == k)
    for (i in dup.rows) {
      record(i, "duplicate_key", "error",
             paste0("Crop key duplicated in rows ", paste(dup.rows, collapse = ", "),
                    "; crop.finder() will error when matching this crop."))
    }
  }

  # ----------- 3. Phenology cross-reference -----------

  has.pheno.match <- rep(NA, n)

  if (!is.null(ref.pheno.data) && !is.null(col.ref.pheno)) {


    if (is.character(ref.pheno.data)) {
      ref.pheno.data <- utils::read.csv(ref.pheno.data)
    } else if (!is.data.frame(ref.pheno.data)) {
      stop("'ref.pheno.data' must be a file path (character) or a data.frame")
    }

    missing.cols <- setdiff(col.ref.pheno, names(df.dictionary))
    if (length(missing.cols) > 0) {
      stop("'col.ref.pheno' columns not found in 'df.dictionary': ", paste(missing.cols, collapse = ", "))
    }
    missing.cols <- setdiff(col.ref.pheno, names(ref.pheno.data))
    if (length(missing.cols) > 0) {
      stop("'col.ref.pheno' columns not found in 'ref.pheno.data': ", paste(missing.cols, collapse = ", "))
    }

    for (i in seq_len(n)) {
      match.i <- fieldcoveR::crop.finder(
        data            = ref.pheno.data,
        columns         = col.ref.pheno,
        values          = unlist(df.dictionary[i, col.ref.pheno, drop = FALSE]),
        single.mode     = FALSE,
        ignore.no.match = TRUE
      )
      n.match <- if (is.null(match.i)) 0 else nrow(match.i)
      has.pheno.match[i] <- n.match > 0
      if (n.match > 1) {
        record(i, "multiple_pheno_matches", "error",
               paste0(n.match, " rows match in 'ref.pheno.data'; crop.finder() will error (single row required)."))
      }
    }
  }

  # ----------- 4. Cover-crop / overwintering status -----------
  # (moved after phenology check; only flagged when relevant)

  is.cover.crop <- rep(FALSE, n)

  pheno.required <- !is.null(ref.pheno.data) && !is.null(col.ref.pheno)

  if (col.dictionary.is.cov %in% names(df.dictionary)) {
    is.cover.crop <- as.logical(df.dictionary[[col.dictionary.is.cov]])

    for (i in which(is.na(is.cover.crop))) {
      # Only flag if this crop actually has a phenological match
      # (i.e. the cover-crop status is relevant to the computation)
      if (!pheno.required || isTRUE(has.pheno.match[i])) {
        record(i, "missing is.cover.crop", "warning",
               paste0("'", col.dictionary.is.cov, "' is NA; downstream code silently defaults to FALSE."))
      }
    }
    is.cover.crop[is.na(is.cover.crop)] <- FALSE

  } else if (pheno.required && any(isTRUE(has.pheno.match))) {
    # Column absent altogether, but needed for at least one matched crop
    record(NA, "missing_column", "warning",
           paste0("Column '", col.dictionary.is.cov, "' is absent from 'df.dictionary'; ",
                  "required for crops with phenological data."))
  }

  if (col.dictionary.is.ovwint %in% names(df.dictionary)) {
    is.ovwint <- as.logical(df.dictionary[[col.dictionary.is.ovwint]])

    for (i in which(is.na(is.ovwint))) {
      if (!pheno.required || isTRUE(has.pheno.match[i])) {
        record(i, "missing is.overwintering", "warning",
               paste0("'", col.dictionary.is.ovwint, "' is NA; downstream code silently defaults to FALSE."))
      }
    }
  }

  # ----------- 5. Reference C-factor cross-reference -----------

  has.Cfactor.match <- rep(NA, n)

  if (!is.null(ref.Cfactor) && !is.null(col.ref.Cfactor)) {

    if (is.character(ref.Cfactor)) {
      ref.Cfactor <- utils::read.csv(ref.Cfactor)
    } else if (!is.data.frame(ref.Cfactor)) {
      stop("'ref.Cfactor' must be a file path (character) or a data.frame")
    }

    missing.cols <- setdiff(col.ref.Cfactor, names(df.dictionary))
    if (length(missing.cols) > 0) {
      stop("'col.ref.Cfactor' columns not found in 'df.dictionary': ", paste(missing.cols, collapse = ", "))
    }
    missing.cols <- setdiff(col.ref.Cfactor, names(ref.Cfactor))
    if (length(missing.cols) > 0) {
      stop("'col.ref.Cfactor' columns not found in 'ref.Cfactor': ", paste(missing.cols, collapse = ", "))
    }

    for (i in seq_len(n)) {
      match.i <- fieldcoveR::crop.finder(
        data            = ref.Cfactor,
        columns         = col.ref.Cfactor,
        values          = unlist(df.dictionary[i, col.ref.Cfactor, drop = FALSE]),
        single.mode     = FALSE,
        ignore.no.match = TRUE
      )
      n.match <- if (is.null(match.i)) 0 else nrow(match.i)
      has.Cfactor.match[i] <- n.match > 0
      if (n.match > 1) {
        record(i, "multiple_Cfactor_matches", "error",
               paste0(n.match, " rows match in 'ref.Cfactor'; crop.finder() will error (single row required)."))
      }
    }
  }

  # ----------- 6. Empty-result crops (no phenology and no reference C-factor) -----------

  if (!is.null(ref.pheno.data) && !is.null(ref.Cfactor)) {

    if (is.character(ref.pheno.data)) {
      ref.pheno.data <- utils::read.csv(ref.pheno.data)
    } else if (!is.data.frame(ref.pheno.data)) {
      stop("'ref.pheno.data' must be a file path (character) or a data.frame")
    }

    for (i in seq_len(n)) {
      if (!isTRUE(is.cover.crop[i]) && isFALSE(has.pheno.match[i]) && isFALSE(has.Cfactor.match[i])) {
        record(i, "empty_result", "error",
               "No phenological data and no reference C-factor match: this crop will silently return NA.")
      }
    }
  }

  # ----------- 7. Soil loss ratio cross-reference -----------

  if (!is.null(ref.SLR.data) && !is.null(col.SLR)) {

    if (is.character(ref.SLR.data)) {
      ref.SLR.data <- utils::read.csv(ref.SLR.data)
    } else if (!is.data.frame(ref.SLR.data)) {
      stop("'ref.SLR.data' must be a file path (character) or a data.frame")
    }

    dict.SLR.cols  <- intersect(col.SLR, names(df.dictionary))
    extra.SLR.cols <- setdiff(col.SLR, names(df.dictionary))

    if (length(extra.SLR.cols) > 0 && is.null(SLR.extra.values)) {
      stop("'col.SLR' includes column(s) not in 'df.dictionary' (", paste(extra.SLR.cols, collapse = ", "),
           "); supply matching values via 'SLR.extra.values'.")
    }

    missing.cols <- setdiff(col.SLR, names(ref.SLR.data))
    if (length(missing.cols) > 0) {
      stop("'col.SLR' columns not found in 'ref.SLR.data': ", paste(missing.cols, collapse = ", "))
    }

    if (!is.null(SLR.extra.values)) {
      missing.cols <- setdiff(extra.SLR.cols, names(as.data.frame(as.list(SLR.extra.values), stringsAsFactors = FALSE)))
      if (length(missing.cols) > 0) {
        stop("'SLR.extra.values' is missing value(s) for: ", paste(missing.cols, collapse = ", "))
      }
    }

    if (is.null(SLR.extra.values)) {
      extra.grid <- data.frame(row.names = 1)
    } else if (is.data.frame(SLR.extra.values)) {
      extra.grid <- SLR.extra.values
    } else {
      extra.grid <- as.data.frame(as.list(SLR.extra.values), stringsAsFactors = FALSE)
    }

    for (i in seq_len(n)) {

      # SLR is only required for crops with phenological data, or for cover crops (even without it)
      if (!isTRUE(has.pheno.match[i]) && !isTRUE(is.cover.crop[i])) next

      for (g in seq_len(nrow(extra.grid))) {

        values.i <- c(
          unlist(df.dictionary[i, dict.SLR.cols, drop = FALSE]),
          if (!is.null(SLR.extra.values)) unlist(extra.grid[g, , drop = FALSE])
        )[col.SLR]

        match.i <- fieldcoveR::crop.finder(
          data            = ref.SLR.data,
          columns         = col.SLR,
          values          = values.i,
          single.mode     = FALSE,
          ignore.no.match = TRUE
        )
        n.match <- if (is.null(match.i)) 0 else nrow(match.i)

        extra.label <- if (is.null(SLR.extra.values)) {
          ""
        } else {
          paste0(" (", paste(names(extra.grid), unlist(extra.grid[g, ]), sep = "=", collapse = ", "), ")")
        }

        if (n.match == 0) {
          record(i, "no_SLR_match", "error",
                 paste0("No match in 'ref.SLR.data'", extra.label, "; compute.crop.Cfactor() will stop() with a fatal error."))
        } else if (n.match > 1) {
          record(i, "multiple_SLR_matches", "error",
                 paste0(n.match, " rows match in 'ref.SLR.data'", extra.label, "; crop.finder() will error (single row required)."))
        }
      }
    }
  }

  # ----------- Assemble result -----------

  issues <- if (length(issues.acc) > 0) {
    do.call(rbind, issues.acc)
  } else {
    data.frame(row = integer(0), crop = character(0), issue = character(0),
               severity = character(0), message = character(0), stringsAsFactors = FALSE)
  }
  issues <- issues[order(issues$row), ]
  rownames(issues) <- NULL

  # ----------- Save output -----------

  if (!missing(save.dir)) {
    file.name <- "dictionary_check"
    if (!missing(note)) {
      file.name <- paste(file.name, note, sep = "_")
    }

    utils::write.csv(
      x            = issues,
      file         = file.path(save.dir, paste0(file.name, ".csv")),
      row.names    = FALSE,
      na           = fileNA,
      fileEncoding = fileEncoding
    )
  }

  # ----------- Return result -----------

  if (return.result) {
    to.return <- issues
  } else {
    to.return <- invisible(NULL)
  }
  return(to.return)
}
