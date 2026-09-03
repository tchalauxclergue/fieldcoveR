#' Compute the long-term C-factor of a crop rotations
#'
#' @description
#' Combines the field-level results of several consecutive years into one row
#' per field: the succession of crops grown over the period, collapsed into a
#' single label (e.g. \code{"Winter wheat - Silage maize - Winter barley"}),
#' every annual C-factor kept as its own column, and the long-term C-factor of
#' the rotation - the mean of the annual values.
#'
#' @details
#' \strong{Input.} \code{df.Cfactor} is a list of the \code{$field.simplified}
#' tables returned by \code{\link{compute.fields.Cfactor}} or
#' \code{\link{compute.fields.Cfactor.rotation}}, one per year. Each element
#' may equally be the complete result list (the \code{$field.simplified}
#' component is then taken automatically) or a path to a saved CSV.
#'
#' \strong{Years.} Unless \code{years} is given, the year of each element is
#' read from the suffix of its annual C-factor column - \code{2024} for
#' \code{rel.Cfac.annual_2024}. Elements are then ordered chronologically, so
#' the crop succession always reads from the earliest to the latest year
#' whatever order the list was given in.
#'
#' \strong{Crop labels.} \code{col.df.crops.type} names the crop as it is
#' given to \code{\link{compute.fields.Cfactor}} (e.g.
#' \code{c("crop_code", "crop_name")}). Because
#' \code{\link{simplify.fields.Cfactor}} prefixes the dominant crop of each
#' field with \code{main.}, each column is looked up first under its own name
#' and then under \code{main.<name>}. Every requested column produces its own
#' collapsed column, named \code{rotation.<name>} - so codes and names give
#' two parallel, readable successions.
#'
#' \strong{Long-term C-factor.} Following the rotation form of the USLE
#' C-factor, the long-term value is the sum of the annual C-factors divided by
#' the length of the rotation. With \code{na.rm = TRUE} (default) the
#' denominator is the number of years for which the field actually has a
#' value (reported as \code{n.year}); with \code{na.rm = FALSE} a field
#' missing from any single year gets \code{NA}.
#'
#' @param df.Cfactor The field-level C-factor tables, one per year. Either a
#'   list whose elements are each a data.frame, a CSV file path, or the
#'   complete result list of \code{\link{compute.fields.Cfactor}} /
#'   \code{\link{compute.fields.Cfactor.rotation}}; or, as a shorthand, a plain
#'   character vector of CSV file paths (e.g. straight from
#'   \code{list.files(..., full.names = TRUE)}). The year of each element is
#'   taken from \code{years} if given, else from the list names, else from the
#'   CSV file name, and finally from the annual C-factor column - see
#'   \code{years}.
#' @param col.df.crops.type Character vector. Column name(s) identifying the
#'   crop, as passed to \code{\link{compute.fields.Cfactor}}. Resolved against
#'   \code{main.<name>} when the plain name is absent.
#' @param col.df.Cfactor.id Character. Column holding the field identifiers,
#'   common to every element of \code{df.Cfactor} (default \code{"field.id"}).
#' @param pattern.Cfactor.annual Character. Prefix of the annual C-factor
#'   column, without its year suffix (default \code{"rel.Cfac.annual"}).
#' @param years Numeric or character vector, or \code{NULL}. The year of each
#'   element of \code{df.Cfactor}, in the same order. Years are coerced to
#'   character (they label the successions and name the period). If \code{NULL}
#'   (default), each element's year is resolved on its own, in this order: the
#'   list name it was given, then a four-digit year read from its CSV file name
#'   (the \code{"Cfactor_[year]_merged_fields_[note].csv"} produced by
#'   \code{\link{compute.fields.Cfactor.rotation.parallel}} is recognised, as
#'   is any four-digit run), and finally the suffix of its annual C-factor
#'   column.
#' @param col.long.term Character or \code{NULL}. Name of the long-term
#'   C-factor column. If \code{NULL} (default), built from
#'   \code{pattern.Cfactor.annual} and the period, e.g.
#'   \code{"rel.Cfac.rotation_2021-2024"}.
#' @param col.df.crops.surf Character or \code{NULL}. Column holding the
#'   cultivated surface of the field (default \code{"area_ha"}), carried over
#'   so that the rotations can be summarised by area afterwards. A field's
#'   surface is averaged over the years it is present. Set to \code{NULL} to
#'   skip it; if the column is found in none of the years, it is simply not
#'   added.
#' @param col.management Character or \code{NULL}. Column holding the
#'   management practice of the field (default \code{"management"}), accepted
#'   either plain or prefixed with \code{main.} as
#'   \code{\link{compute.fields.Cfactor}} returns it. When at least one year
#'   carries it, the practice is written out as a succession,
#'   \code{rotation.[col.management]}, one entry per year like the crop ones -
#'   so that a field changing practice during the window stays visible, and so
#'   that \code{\link{rotations.pattern}} and
#'   \code{\link{rotations.statistics}} find it already there. Set to
#'   \code{NULL} to skip it; if no year carries it, it is simply not added.
#' @param management.default Character. Practice given to the fields, and to
#'   the years, that carry none (default \code{"conventional"}).
#' @param sep Character. Separator between successive crops in the collapsed
#'   rotation label (default \code{" > "}).
#' @param digits.Cfac Integer. Decimal places for the long-term C-factor
#'   (default \code{2}).
#' @param digits.surf Integer. Decimal places for the cultivated surface
#'   (default \code{2}).
#' @param na.rm Logical. If \code{TRUE} (default), fields missing from some of
#'   the years are averaged over the years they do have; if \code{FALSE}, they
#'   get \code{NA}.
#' @param save.dir Character. Directory to save the output CSV to. Defaults to
#'   \code{getwd()} if missing.
#' @param note Character. Optional suffix appended to the output filename.
#' @param save.result Logical. If \code{TRUE} (default), saves the result to a
#'   CSV file in \code{save.dir}.
#' @param return.result Logical. If \code{TRUE} (default), returns the result;
#'   if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character string. The string to use for missing values in the
#'   data (default: \code{"NA"}).
#' @param fileEncoding Character string. If non-empty declares the encoding to
#'   be used on a file (not a connection) so the character data can be
#'   re-encoded as they are written. See \code{\link[base]{file}}.
#' @param verbose Logical. If \code{TRUE} (default), prints a summary of the
#'   period and of the fields found.
#'
#' @return
#'   A data.frame with one row per field, holding:
#'   \itemize{
#'     \item \code{col.df.Cfactor.id}: the field identifier.
#'     \item \code{rotation.<crop column>}: the crop succession over the
#'       period, one column per entry of \code{col.df.crops.type}.
#'     \item \code{n.year}: the number of years the field has a C-factor for.
#'     \item one column per year, the annual C-factors, under their original
#'       names.
#'     \item \code{col.df.crops.surf}: the cultivated surface of the field,
#'       averaged over the years it is present (omitted when
#'       \code{col.df.crops.surf = NULL} or the column is not found).
#'     \item \code{col.long.term}: the long-term C-factor of the rotation.
#'   }
#'   Fields absent from a given year are \code{NA} in that year's column, and
#'   contribute \code{NA} to the crop succession.
#'
#'   If \code{return.result = FALSE}, invisibly returns \code{NULL} (the
#'   result is still saved if \code{save.result = TRUE}).
#'
#' @seealso \code{\link{compute.fields.Cfactor}},
#'   \code{\link{compute.fields.Cfactor.rotation}},
#'   \code{\link{simplify.fields.Cfactor}}
#'
#' @examples
#' \dontrun{
#' # one 'compute.fields.Cfactor.rotation()' run per year
#' rotations <- compute.rotations.Cfactor(
#'   df.Cfactor        = list(res.2021, res.2022, res.2023, res.2024),
#'   col.df.crops.type = c("crop_code", "crop_name"),
#'   save.dir          = "./outputs/",
#'   note              = "2021-2024"
#' )
#'
#' rotations[, c("field.id", "rotation.crop_name", "n.year")]
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
compute.rotations.Cfactor <- function(
    df.Cfactor,
    col.df.crops.type,
    col.df.Cfactor.id      = "field.id",
    pattern.Cfactor.annual = "rel.Cfac.annual",
    years                  = NULL,
    col.long.term          = NULL,
    col.df.crops.surf      = "area_ha",
    col.management         = "management",
    management.default     = "conventional",
    sep                    = " > ",
    digits.Cfac            = 2,
    digits.surf            = 2,
    na.rm                  = TRUE,
    save.dir,
    note,
    save.result            = TRUE,
    return.result          = TRUE,
    fileNA                 = "NA",
    fileEncoding           = "",
    verbose                = TRUE
) {

  # ----- Input validation -----

  # A bare character vector of CSV paths - typically straight from
  # 'list.files(..., full.names = TRUE)' - is the common way to point at the
  # yearly results saved on disk. Accept it by wrapping each path into its own
  # element, so the rest of the function only ever sees a list.
  if (is.character(df.Cfactor)) {
    df.Cfactor <- as.list(df.Cfactor)
  }

  if (missing(df.Cfactor) || !is.list(df.Cfactor) || is.data.frame(df.Cfactor)) {
    stop("'df.Cfactor' must be a list of field-level C-factor tables (one per year), ",
         "or a character vector of CSV file paths.")
  }
  if (length(df.Cfactor) < 2) {
    stop("'df.Cfactor' must hold at least two years to describe a rotation (got ", length(df.Cfactor), ").")
  }
  if (missing(col.df.crops.type) || length(col.df.crops.type) == 0) {
    stop("'col.df.crops.type' must name at least one column identifying the crop.")
  }

  if (missing(save.dir)) {
    save.dir <- getwd()
  } else if (!dir.exists(save.dir)) {
    stop("'save.dir' do not exists")
  }


  # ----- Load each year -----

  # Remember where each year came from, before the elements are replaced by the
  # loaded tables: the list names (when the caller named its elements) and the
  # source file path (when the element is a CSV path). Both are candidate
  # sources for the year of the element - see 'Resolve the period' below.
  list.names <- names(df.Cfactor)
  src.paths  <- vapply(df.Cfactor, function(x) {
    if (is.character(x) && length(x) == 1) { x } else { NA_character_ }
  }, character(1))

  # Accept a data.frame, a CSV path, or the whole result list of
  # compute.fields.Cfactor() / compute.fields.Cfactor.rotation().
  df.list <- lapply(seq_along(df.Cfactor), function(i) {

    x <- df.Cfactor[[i]]

    if (is.list(x) && !is.data.frame(x) && "field.simplified" %in% names(x)) {
      x <- x[["field.simplified"]]
    }

    if (is.character(x)) {
      if (!file.exists(x)) {
        stop("The file path provided for element ", i, " of 'df.Cfactor' does not exist: ", x)
      }
      # 'check.names = FALSE' keeps headers such as "rel.Cfac.annual_2024" intact
      x <- utils::read.csv(x, check.names = FALSE)
    }

    if (!is.data.frame(x)) {
      stop("Element ", i, " of 'df.Cfactor' must be a data.frame, a file path, ",
           "or a result list holding a '$field.simplified' table.")
    }

    x <- as.data.frame(x)

    if (!col.df.Cfactor.id %in% names(x)) {
      stop("'col.df.Cfactor.id' ('", col.df.Cfactor.id, "') was not found in element ", i,
           " of 'df.Cfactor'. Available columns: ", paste(names(x), collapse = ", "))
    }

    return(x)
  })


  # ----- Locate the annual C-factor column of each year -----

  prefix <- paste0(pattern.Cfactor.annual, "_")

  annual.cols <- vapply(seq_along(df.list), function(i) {

    hits <- names(df.list[[i]])[startsWith(names(df.list[[i]]), prefix)]

    if (length(hits) == 0) {
      stop("No annual C-factor column starting with '", prefix, "' in element ", i,
           " of 'df.Cfactor'. Available columns: ", paste(names(df.list[[i]]), collapse = ", "),
           "\n See 'pattern.Cfactor.annual'.")
    }
    if (length(hits) > 1) {
      stop("Several columns start with '", prefix, "' in element ", i,
           " of 'df.Cfactor': ", paste(hits, collapse = ", "),
           "\n The annual C-factor of each year must be unambiguous.")
    }

    return(hits)
  }, character(1))


  # ----- Resolve the period -----

  # Pull a four-digit year out of a string. The results saved by
  # 'compute.fields.Cfactor.rotation.parallel()' are named
  # "Cfactor_[year]_merged_fields_[note].csv", so that pattern is tried first;
  # otherwise the first four-digit run is taken (which also covers a bare year
  # used as a list name, e.g. "2024").
  extract.year <- function(s) {
    if (is.na(s) || !nzchar(s)) { return(NA_character_) }
    m <- regmatches(s, regexpr("Cfactor_[0-9]{4}_", s))
    if (length(m) == 1) { return(regmatches(m, regexpr("[0-9]{4}", m))) }
    m <- regmatches(s, regexpr("[0-9]{4}", s))
    if (length(m) == 1) { return(m) }
    return(NA_character_)
  }

  if (is.null(years)) {

    # Each element resolves its own year, through a fallback chain: the list
    # name it was given, then the name of the CSV file it was read from, then -
    # as before - the suffix of its annual C-factor column. This lets an
    # unnamed 'list.files()' vector work on the file names alone, while still
    # honouring names when the caller supplied them.
    years <- vapply(seq_along(df.list), function(i) {

      from.name <- if (!is.null(list.names) && !is.na(list.names[[i]]) && nzchar(list.names[[i]])) {
        y <- extract.year(list.names[[i]])
        if (!is.na(y)) { y } else { list.names[[i]] }  # a non-year name is taken verbatim
      } else { NA_character_ }
      if (!is.na(from.name)) { return(from.name) }

      from.file <- extract.year(basename(src.paths[[i]]))
      if (!is.na(from.file)) { return(from.file) }

      # e.g. "rel.Cfac.annual_2024" -> "2024"
      substring(annual.cols[[i]], nchar(prefix) + 1L)
    }, character(1))

  } else if (length(years) != length(df.list)) {
    stop("'years' must have one entry per element of 'df.Cfactor' (got ",
         length(years), " and ", length(df.list), ").")
  }

  years <- as.character(years)

  if (anyDuplicated(years)) {
    stop("Duplicated years in the period: ",
         paste(unique(years[duplicated(years)]), collapse = ", "),
         "\n Each element of 'df.Cfactor' must describe a different year.")
  }

  # order the years chronologically, so that the crop succession always reads
  # from the earliest to the latest
  years.num <- suppressWarnings(as.numeric(years))
  ord       <- if (anyNA(years.num)) seq_along(years) else order(years.num)

  df.list     <- df.list[ord]
  annual.cols <- annual.cols[ord]
  years       <- years[ord]

  n.years <- length(years)

  if (is.null(col.long.term)) {
    col.long.term <- paste0(
      sub("\\.annual$", ".rotation", pattern.Cfactor.annual),
      "_", years[[1]], "-", years[[n.years]]
    )
  }


  # ----- Every field of the period -----

  all.ids <- sort(unique(unlist(lapply(df.list, function(d) as.character(d[[col.df.Cfactor.id]])))))

  if (length(all.ids) == 0) {
    stop("No field identifier found in 'df.Cfactor'.")
  }

  # row of each field within each year (NA when the field is absent that year)
  row.idx <- lapply(df.list, function(d) match(all.ids, as.character(d[[col.df.Cfactor.id]])))


  # ----- Crop succession, one collapsed column per crop column -----

  # In '$field.simplified' the dominant crop is prefixed with 'main.', so
  # accept both the plain name and the prefixed one.
  resolve.col <- function(nms, col) {
    if (col %in% nms)                    return(col)
    if (paste0("main.", col) %in% nms)   return(paste0("main.", col))
    return(NA_character_)
  }

  rotation.cols <- list()

  for (col in col.df.crops.type) {

    crops <- matrix(NA_character_, nrow = length(all.ids), ncol = n.years)

    for (i in seq_len(n.years)) {

      nm <- resolve.col(names(df.list[[i]]), col)

      if (is.na(nm)) {
        stop("Neither '", col, "' nor 'main.", col, "' was found in element ", i,
             " of 'df.Cfactor' (year ", years[[i]], "). Available columns: ",
             paste(names(df.list[[i]]), collapse = ", "))
      }

      crops[, i] <- as.character(df.list[[i]][[nm]])[row.idx[[i]]]
    }

    rotation.cols[[paste0("rotation.", col)]] <- apply(crops, 1, paste, collapse = sep)
  }


  # ----- Management practice, carried through as its own succession -----

  # The practice is not a crop, so it is never part of 'col.df.crops.type'. It
  # is picked up on its own whenever the yearly results carry it, so that
  # 'rotations.pattern()' and 'rotations.statistics()' find it already there
  # and no longer have to be handed a separate declaration list. Its succession
  # is built exactly like the crop ones - one entry per year - so that a field
  # changing practice during the window remains visible.
  has.management <- !is.null(col.management) &&
    any(vapply(df.list, function(d) !is.na(resolve.col(names(d), col.management)), logical(1)))

  if (has.management) {

    practice <- matrix(NA_character_, nrow = length(all.ids), ncol = n.years)

    for (i in seq_len(n.years)) {

      nm <- resolve.col(names(df.list[[i]]), col.management)

      # A year that does not carry the practice is not an error: the fields of
      # that year simply fall back on the default.
      practice[, i] <- if (is.na(nm)) {
        rep(management.default, length(all.ids))
      } else {
        as.character(df.list[[i]][[nm]])[row.idx[[i]]]
      }
    }

    practice[is.na(practice) | practice == ""] <- management.default

    rotation.cols[[paste0("rotation.", col.management)]] <- apply(practice, 1, paste, collapse = sep)

    if (verbose) {
      message("   ...management practice carried through as 'rotation.", col.management, "'")
    }
  }


  # ----- Cultivated surface of the field -----

  # The surface is carried over so that the rotations can be weighted and
  # summarised by area afterwards (see 'rotations.statistics()'). A field's
  # surface should not change from one year to the next, so the mean over the
  # years it is present is used.
  surface <- NULL

  if (!is.null(col.df.crops.surf)) {

    surf.mat  <- matrix(NA_real_, nrow = length(all.ids), ncol = n.years)
    surf.found <- FALSE

    for (i in seq_len(n.years)) {

      nm <- resolve.col(names(df.list[[i]]), col.df.crops.surf)

      if (!is.na(nm)) {
        surf.found <- TRUE
        surf.mat[, i] <- suppressWarnings(as.numeric(df.list[[i]][[nm]]))[row.idx[[i]]]
      }
    }

    if (surf.found) {
      n.surf  <- rowSums(!is.na(surf.mat))
      surface <- round(rowSums(surf.mat, na.rm = TRUE) / n.surf, digits = digits.surf)
      surface[n.surf == 0] <- NA_real_

    } else if (verbose) {
      message("No '", col.df.crops.surf, "' column found in 'df.Cfactor': ",
              "the cultivated surface is not carried over.")
    }
  }


  # ----- Annual C-factors, one column per year -----

  annual <- matrix(
    NA_real_,
    nrow     = length(all.ids),
    ncol     = n.years,
    dimnames = list(NULL, paste0(prefix, years))
  )

  for (i in seq_len(n.years)) {
    annual[, i] <- suppressWarnings(as.numeric(df.list[[i]][[annual.cols[[i]]]]))[row.idx[[i]]]
  }


  # ----- Long-term C-factor of the rotation -----

  n.year <- rowSums(!is.na(annual))

  if (na.rm) {
    long.term <- rowSums(annual, na.rm = TRUE) / n.year
    long.term[n.year == 0] <- NA_real_
  } else {
    long.term <- rowSums(annual) / n.years
  }

  long.term <- round(long.term, digits = digits.Cfac)


  # ----- Assemble -----

  result <- data.frame(all.ids, stringsAsFactors = FALSE, check.names = FALSE)
  names(result) <- col.df.Cfactor.id

  result <- cbind(
    result,
    as.data.frame(rotation.cols, stringsAsFactors = FALSE, check.names = FALSE),
    "n.year" = as.integer(n.year),
    as.data.frame(annual, check.names = FALSE),
    stringsAsFactors = FALSE
  )

  if (!is.null(surface)) {
    result[[col.df.crops.surf]] <- surface
  }

  result[[col.long.term]] <- long.term
  row.names(result) <- NULL

  if (verbose) {
    message(
      "Long-term rotation over ", n.years, " year(s) (", years[[1]], "-", years[[n.years]], "), ",
      length(all.ids), " field(s).",
      if (any(n.year < n.years)) {
        paste0("\n  <!> ", sum(n.year < n.years), " field(s) are missing from at least one year.")
      } else { "" }
    )
  }


  # ----- Save -----

  if (save.result) {

    base.name <- paste("Cfactor", paste0(years[[1]], "-", years[[n.years]]), "long-term-rotation", sep = "_")
    if (!missing(note)) {
      base.name <- paste(base.name, note, sep = "_")
    }

    utils::write.csv(
      x            = result,
      file         = file.path(save.dir, paste0(base.name, ".csv")),
      row.names    = FALSE,
      na           = fileNA,
      fileEncoding = fileEncoding
    )
  }


  # ----- Return -----

  if (!return.result) {
    return(invisible(NULL))
  }

  return(result)
}
