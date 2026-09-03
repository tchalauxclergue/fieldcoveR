#' Recognise the underlying pattern of a crop succession
#'
#' @description
#' Finds, for every field of a \code{\link{compute.rotations.Cfactor}}
#' result, the shortest crop cycle its succession repeats, and expresses that
#' cycle in a canonical form. Fields that follow the same rotation but were
#' observed from a different point of the cycle therefore end up with the same
#' pattern, and can be grouped together by
#' \code{\link{rotations.statistics}}.
#'
#' @details
#' \strong{The cycle.} The observation window rarely starts where the rotation
#' does, and rarely covers a whole number of cycles. The shortest period
#' \eqn{p} is taken as the smallest shift for which the succession repeats
#' itself, allowing the last cycle to be truncated: for
#' \code{"wheat > barley > potato > wheat > barley"} over five years,
#' \eqn{p = 3}.
#'
#' \strong{The canonical form.} A cycle of length \eqn{p} can be written in
#' \eqn{p} ways, one per starting crop. The one retained is the first in
#' alphabetical order (compared byte-wise, so the result does not depend on
#' the locale). The starting crop is therefore a convention, not agronomically
#' meaningful - its purpose is that every phase of a cycle collapses onto the
#' same label:
#' \itemize{
#'   \item \code{"wheat > barley > potato > wheat > barley"} and
#'     \code{"barley > potato > wheat > barley > potato"} are the same
#'     three-year cycle seen from two different years, and share the pattern
#'     \code{"barley > potato > wheat"};
#'   \item \code{"barley > wheat > potato > barley > wheat"} uses the same
#'     three crops in a different order, and is a distinct rotation:
#'     \code{"barley > wheat > potato"}.
#' }
#'
#' \strong{Several crop columns.} When \code{col.rotation} names more than one
#' column (typically the crop codes and the crop names), the period and the
#' starting point are determined once on \code{col.reference} and the very
#' same shift is applied to the others - so the codes and the names always
#' describe the same phase of the cycle.
#'
#' \strong{What is not detected.} The period is read from the succession as it
#' stands: a crop absent from the reference table (\code{NA} in the
#' succession) counts as its own crop, and any deviation from the rotation -
#' a catch crop inserted once, a year of grassland - lengthens the period.
#' A pattern equal in length to the observation window (\code{n.repeat = 1})
#' simply means no repetition was seen, and the canonical form is then an
#' assumption rather than an observation.
#'
#' @param df.rotations data.frame, or a CSV file path: the field-level
#'   rotations returned by \code{\link{compute.rotations.Cfactor}}.
#' @param col.rotation Character vector or \code{NULL}. Columns holding the
#'   crop succession. If \code{NULL} (default), every column whose name starts
#'   with \code{"rotation."} is used.
#' @param col.reference Character or \code{NULL}. The column of
#'   \code{col.rotation} used to determine the period and the starting point.
#'   If \code{NULL} (default), the first one.
#' @param sep Character. Separator between successive crops within the
#'   succession (default \code{" > "}), as used by
#'   \code{\link{compute.rotations.Cfactor}}.
#' @param prefix Character. Prefix of the columns added to
#'   \code{df.rotations} (default \code{"pattern."}).
#' @param incomplete Character. How to treat the years for which a field was not
#'   recorded, which appear in the succession as \code{NA} (a real gap, or the
#'   years before a field enters or after it leaves the records). One of:
#'   \code{"keep"} (default) treats \code{NA} as an ordinary crop, so
#'   \code{"451 > NA > NA"} is a genuine three-year cycle; \code{"trim"} drops
#'   the leading and trailing \code{NA} of each field before the cycle is
#'   recognised, keeping any interior gap, so \code{"NA > 115 > 131 > NA"}
#'   becomes \code{"115 > 131"} - the safe choice, as an edge \code{NA} only
#'   means the field's records are shorter than the window; \code{"drop"}
#'   removes every \code{NA}, closing interior gaps too, so
#'   \code{"115 > NA > 131"} becomes \code{"115 > 131"} - use it only when a gap
#'   should be read as an unrecorded but continuous rotation. \code{n.cycle} and
#'   \code{n.repeat} are then computed on what remains. A field left with no
#'   recorded year yields \code{NA} patterns and \code{n.cycle = NA}.
#' @param fields.management Optional. The management practice of the fields, as
#'   a path to a CSV file, a data.frame or a named vector - see
#'   \code{\link{get.fields.management}}. Only needed when the practice is not
#'   already on \code{df.rotations}, either as \code{col.management} or as the
#'   per-year succession \code{rotation.[col.management]} that
#'   \code{\link{compute.rotations.Cfactor}} carries down (default
#'   \code{NULL}).
#' @param col.management.id Character. Column of \code{fields.management}
#'   holding the field identifiers, when it is a file path or a data.frame
#'   (default \code{"field.id"}).
#' @param col.management Character. Name of the management practice column
#'   (default \code{"management"}). The matching succession column
#'   \code{rotation.[col.management]} is excluded from the automatically
#'   detected \code{col.rotation}, so that the practice never takes part in the
#'   cycle recognition.
#' @param col.field.id Character. Column of \code{df.rotations} holding the
#'   field identifiers, used to match \code{fields.management} (default
#'   \code{"field.id"}).
#' @param management.rule Character. How a per-year practice succession is
#'   reduced to one practice per field, for fields that changed practice
#'   part-way through the window: \code{"last"} (default) takes the most recent
#'   year, \code{"first"} the earliest, and \code{"most"} the practice seen in
#'   the greatest number of years. The succession itself is left untouched, so
#'   another rule can be applied afterwards.
#' @param management.default Character. Practice given to the fields that no
#'   source names (default \code{"conventional"}).
#' @param save.dir Character. Directory to save the output CSV to. Defaults to
#'   \code{getwd()} if missing.
#' @param note Character. Optional suffix appended to the output filename.
#' @param save.result Logical. If \code{TRUE}, saves the result to a CSV file in
#'   \code{save.dir}, named
#'   \code{"Cfactor_rotations-pattern_[incomplete]_[note].csv"}, where
#'   \code{[incomplete]} appears only when \code{incomplete} is \code{"trim"} or
#'   \code{"drop"}. \code{\link{rotations.statistics}} calls this function with
#'   \code{save.result = FALSE}, so that summarising the rotations does not
#'   silently write a second file (default \code{FALSE}).
#' @param return.result Logical. If \code{TRUE} (default), returns the result;
#'   if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character string. The string to use for missing values in the
#'   data (default: \code{"NA"}).
#' @param fileEncoding Character string. If non-empty declares the encoding to
#'   be used on a file (not a connection) so the character data can be
#'   re-encoded as they are written. See \code{\link[base]{file}}.
#' @param verbose Logical. If \code{TRUE} (default), reports how many distinct
#'   patterns were recognised.
#'
#' @return
#'   \code{df.rotations} with three kinds of column added:
#'   \itemize{
#'     \item \code{<prefix><rotation column>}: the canonical cycle, one per
#'       entry of \code{col.rotation}.
#'     \item \code{n.cycle}: the length of the cycle, in years.
#'     \item \code{n.repeat}: how many times the cycle is covered by the
#'       observation window (\code{1} means no repetition was observed).
#'   }
#'
#'   Plus \code{col.management}, a character column, when the management
#'   practice was available or could be derived - see \code{fields.management}.
#'
#'   If \code{return.result = FALSE}, invisibly returns \code{NULL} (the
#'   result is still saved if \code{save.result = TRUE}).
#'
#' @seealso \code{\link{rotations.statistics}},
#'   \code{\link{compute.rotations.Cfactor}}
#'
#' @examples
#' rotations <- data.frame(
#'   field.id           = c("A", "B", "C"),
#'   rotation.crop_name = c(
#'     "wheat > barley > potato > wheat > barley", # same cycle,
#'     "barley > potato > wheat > barley > potato", # seen one year later
#'     "barley > wheat > potato > barley > wheat"  # a different order
#'   ),
#'   stringsAsFactors = FALSE
#' )
#'
#' rotations.pattern(rotations, save.result = FALSE, verbose = FALSE)
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
rotations.pattern <- function(
    df.rotations,
    col.rotation   = NULL,
    col.reference  = NULL,
    sep            = " > ",
    prefix         = "pattern.",
    incomplete     = c("keep", "trim", "drop"),
    fields.management  = NULL,
    col.management.id  = "field.id",
    col.management     = "management",
    col.field.id       = "field.id",
    management.rule    = c("last", "first", "most"),
    management.default = "conventional",
    save.dir,
    note,
    save.result    = FALSE,
    return.result  = TRUE,
    fileNA         = "NA",
    fileEncoding   = "",
    verbose        = TRUE
) {

  # ----- Input validation -----

  incomplete <- match.arg(incomplete)

  if (is.character(df.rotations)) {
    if (!file.exists(df.rotations)) {
      stop("The file path provided for 'df.rotations' does not exist: ", df.rotations)
    }
    if (verbose) message("Loading 'df.rotations' from path: ", df.rotations)
    df.rotations <- utils::read.csv(df.rotations, check.names = FALSE)

  } else if (!is.data.frame(df.rotations)) {
    stop("'df.rotations' must be a file path (character) or a data.frame.")
  }

  df.rotations <- as.data.frame(df.rotations)

  if (nrow(df.rotations) == 0) {
    stop("'df.rotations' is empty.")
  }

  # The management practice is not a crop: it must never take part in the
  # cycle recognition, or a rotation farmed two ways would be split into two.
  # It is therefore kept out of the automatically detected succession columns -
  # but not out of an explicit 'col.rotation', which is the caller's decision.
  col.rotation.management <- paste0("rotation.", col.management)

  if (is.null(col.rotation)) {
    col.rotation <- setdiff(
      grep("^rotation\\.", names(df.rotations), value = TRUE),
      col.rotation.management
    )
  }

  if (length(col.rotation) == 0) {
    stop("No crop succession column found in 'df.rotations'. Expected one or more ",
         "columns starting with 'rotation.', as produced by ",
         "'compute.rotations.Cfactor()' - see 'col.rotation'. Available columns: ",
         paste(names(df.rotations), collapse = ", "))
  }

  missing.rot <- setdiff(col.rotation, names(df.rotations))
  if (length(missing.rot) > 0) {
    stop("'col.rotation' column(s) not found in 'df.rotations': ", paste(missing.rot, collapse = ", "))
  }

  if (is.null(col.reference)) {
    col.reference <- col.rotation[[1]]
  } else if (!col.reference %in% col.rotation) {
    stop("'col.reference' ('", col.reference, "') must be one of 'col.rotation': ",
         paste(col.rotation, collapse = ", "))
  }


  # ----- Management practice -----

  # Resolved from whichever source is available: a column already there, the
  # 'rotation.[col.management]' succession that 'compute.rotations.Cfactor()'
  # now carries, or a declaration list handed in here.
  df.rotations <- fieldcoveR::add.management.status(
    df                 = df.rotations,
    fields.management  = fields.management,
    col.management.id  = col.management.id,
    col.management     = col.management,
    col.field.id       = col.field.id,
    management.rule    = management.rule,
    management.default = management.default,
    sep                = sep,
    verbose            = verbose
  )


  # ----- Helpers -----

  # Shortest period of a succession, allowing the last cycle to be truncated.
  smallest.period <- function(x) {
    n <- length(x)
    for (p in seq_len(n)) {
      # x repeats itself with a shift of p
      if (all(x[seq_len(n - p)] == x[seq_len(n - p) + p])) {
        return(p)
      }
    }
    return(n)
  }

  # Starting point of the canonical form: the alphabetically first of the p
  # ways of writing the cycle. 'method = "radix"' compares byte-wise, so the
  # choice does not depend on the locale of the machine.
  canonical.shift <- function(cycle) {
    p <- length(cycle)
    if (p <= 1) return(0L)

    written <- vapply(seq_len(p) - 1L, function(k) {
      paste(cycle[((seq_len(p) + k - 1L) %% p) + 1L], collapse = sep)
    }, character(1))

    return(order(written, method = "radix")[[1]] - 1L)
  }

  shift.cycle <- function(cycle, k) {
    p <- length(cycle)
    return(cycle[((seq_len(p) + k - 1L) %% p) + 1L])
  }

  # A year with no record. 'compute.rotations.Cfactor()' writes those as the
  # string "NA" in the succession (an empty string is treated the same way);
  # an actual NA from 'strsplit' is covered too.
  is.missing.year <- function(v) { is.na(v) | v == "NA" | v == "" }


  # ----- Recognise each distinct succession once -----

  # Many fields share the same succession: work on the distinct ones and map
  # the result back, rather than splitting the same string over and over.
  keys    <- do.call(paste, c(lapply(df.rotations[col.rotation], as.character), sep = "\r"))
  key.lvl <- unique(keys)
  key.map <- match(keys, key.lvl)
  first   <- match(key.lvl, keys)

  patterns <- matrix(NA_character_, nrow = length(key.lvl), ncol = length(col.rotation),
                     dimnames = list(NULL, paste0(prefix, col.rotation)))
  n.cycle  <- integer(length(key.lvl))
  n.year   <- integer(length(key.lvl))

  for (i in seq_along(key.lvl)) {

    seqs <- lapply(col.rotation, function(cc) {
      s <- strsplit(as.character(df.rotations[[cc]][[first[[i]]]]), sep, fixed = TRUE)[[1]]
      s[is.na(s)] <- "NA"
      return(s)
    })
    names(seqs) <- col.rotation

    # Validate alignment BEFORE any trimming, so a genuinely misaligned column
    # (e.g. a crop name split by 'sep') is still caught on the full length.
    lengths.ok <- vapply(seqs, length, integer(1)) == length(seqs[[col.reference]])
    if (!all(lengths.ok)) {
      stop("The succession columns do not hold the same number of years for '",
           df.rotations[[col.reference]][[first[[i]]]], "': ",
           paste0(col.rotation, " (", vapply(seqs, length, integer(1)), ")", collapse = ", "),
           "\n Check 'sep' - a crop name containing the separator would be split in two.")
    }

    # Unrecorded years, dropped before the cycle is recognised (see 'incomplete').
    # The reference column drives which positions to drop, and the same positions
    # are removed from every column so that they stay aligned. A dropped year is
    # missing in all crop columns at once, so the reference is a faithful guide.
    if (incomplete != "keep") {
      miss <- is.missing.year(seqs[[col.reference]])
      if (any(miss)) {
        keep.idx <- if (incomplete == "trim") {
          kept <- which(!miss)
          if (length(kept) == 0) { integer(0) } else { seq.int(min(kept), max(kept)) }
        } else {                       # "drop": every missing year removed
          which(!miss)
        }
        seqs <- lapply(seqs, function(s) s[keep.idx])
      }
    }

    ref <- seqs[[col.reference]]

    if (length(ref) == 0) {
      patterns[i, ] <- NA_character_
      n.cycle[[i]]  <- NA_integer_
      n.year[[i]]   <- 0L
      next
    }

    p <- smallest.period(ref)
    k <- canonical.shift(ref[seq_len(p)])

    for (j in seq_along(col.rotation)) {
      patterns[i, j] <- paste(shift.cycle(seqs[[j]][seq_len(p)], k), collapse = sep)
    }

    n.cycle[[i]] <- p
    n.year[[i]]  <- length(ref)
  }


  # ----- Add to the table -----

  result <- cbind(
    df.rotations,
    as.data.frame(patterns[key.map, , drop = FALSE], stringsAsFactors = FALSE, check.names = FALSE),
    "n.cycle"  = n.cycle[key.map],
    "n.repeat" = round(n.year[key.map] / n.cycle[key.map], 2),
    stringsAsFactors = FALSE
  )
  row.names(result) <- NULL

  if (verbose) {
    n.pattern <- length(unique(patterns[, 1]))
    message(
      n.pattern, " distinct rotation pattern(s) recognised from ",
      length(key.lvl), " succession(s).",
      if (n.pattern < length(key.lvl)) {
        paste0("\n  ", length(key.lvl) - n.pattern,
               " succession(s) were the same cycle seen from another year.")
      } else { "" }
    )
  }


  # ----- Save -----

  if (save.result) {

    if (missing(save.dir)) {
      save.dir <- getwd()
    } else if (!dir.exists(save.dir)) {
      stop("'save.dir' do not exists")
    }

    base.name <- "Cfactor_rotations-pattern"

    # Record how the unrecorded years were handled, when they were - so a
    # trimmed run is not mistaken for the default one on disk.
    if (incomplete != "keep") {
      base.name <- paste(base.name, incomplete, sep = "_")
    }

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
