#' Summarise fields and C-factors per crop rotation
#'
#' @description
#' Groups the field-level rotations returned by
#' \code{\link{compute.rotations.Cfactor}} by the crop succession they
#' follow, and describes each of them: how many fields it covers, the surface
#' it occupies, and the distribution of the long-term C-factor across those
#' fields.
#'
#' @details
#' \strong{Grouping.} Fields are grouped on their crop succession, i.e. the
#' \code{rotation.*} columns produced by
#' \code{\link{compute.rotations.Cfactor}}. When several of them are present
#' (typically \code{rotation.crop_code} and \code{rotation.crop_name}) they
#' describe the very same succession, so grouping on all of them is equivalent
#' to grouping on any one - and keeps both labels in the output.
#'
#' \strong{Phase of the rotation.} The observation window rarely starts where
#' the rotation does, so two fields following the same cycle can show
#' different successions -
#' \code{"wheat > barley > potato > wheat > barley"} and
#' \code{"barley > potato > wheat > barley > potato"} are the same three-year
#' rotation, one year apart. By default (\code{detect.pattern = TRUE}) the
#' underlying cycle of each field is recognised by
#' \code{\link{rotations.pattern}} and the statistics are computed on it, so
#' those two fields count as one rotation and the reported \code{n.cycle}
#' gives its length. Set \code{detect.pattern = FALSE} to group on the raw
#' successions instead, each phase then counting as a rotation of its own.
#'
#' \strong{Statistics.} Each group is described by the number of fields, the
#' total, mean, standard deviation, median and inter-quartile range of the
#' field surfaces, and the mean, standard deviation, median and inter-quartile
#' range of the long-term C-factor. Standard deviations are \code{NA} for a
#' rotation followed by a single field, as is expected of a sample standard
#' deviation. Fields whose C-factor is \code{NA} (present in none of the
#' years) are ignored by the C-factor statistics but still counted in
#' \code{n.field}.
#'
#' \strong{Weighting by surface.} \code{Cfac.mean} treats every field alike,
#' whatever its size. When a surface is available, \code{Cfac.surf.weighted}
#' is also returned: the mean of the field C-factors weighted by their area,
#' \eqn{\sum(C_i \cdot a_i) / \sum a_i}. The two answer different questions -
#' the plain mean describes the \emph{fields} that follow a rotation, the
#' weighted one describes the \emph{land} under it, and is the value to carry
#' into an erosion budget. They diverge whenever field size and C-factor are
#' related, for instance when a rotation is held by many small parcels and a
#' few large ones.
#'
#' \strong{Order.} Rows are returned from the most to the least widespread
#' rotation - by number of fields, then by total surface - so the dominant
#' successions of a study area come first.
#'
#' @param df.rotations data.frame, or a CSV file path: the field-level
#'   rotations returned by \code{\link{compute.rotations.Cfactor}}.
#' @param col.rotation Character vector or \code{NULL}. Columns holding the
#'   crop succession to group on. If \code{NULL} (default), every column whose
#'   name starts with \code{"rotation."} is used.
#' @param detect.pattern Logical. If \code{TRUE} (default), the underlying
#'   cycle of each succession is recognised by
#'   \code{\link{rotations.pattern}} first, so that fields following the same
#'   rotation from a different starting year are grouped together. If
#'   \code{FALSE}, the raw successions are grouped as they are.
#' @param col.reference Character or \code{NULL}. Passed to
#'   \code{\link{rotations.pattern}}: the succession column driving the
#'   recognition. If \code{NULL} (default), the first of
#'   \code{col.rotation}.
#' @param incomplete Character. How the years a field was not recorded (the
#'   \code{NA} of a succession) are treated before the cycle is recognised:
#'   \code{"keep"} (default), \code{"trim"} or \code{"drop"} - see
#'   \code{\link{rotations.pattern}}. Only used when \code{detect.pattern = TRUE};
#'   \code{"trim"} is what lets a field recorded for only part of the window
#'   group with the others following the same rotation.
#' @param sep Character. Separator between successive crops within the
#'   succession (default \code{" > "}), as used by
#'   \code{\link{compute.rotations.Cfactor}}. Only used when
#'   \code{detect.pattern = TRUE}.
#' @param col.Cfactor Character or \code{NULL}. Column holding the long-term
#'   C-factor. If \code{NULL} (default), the column whose name starts with
#'   \code{pattern.Cfactor.rotation} is used.
#' @param pattern.Cfactor.rotation Character. Prefix used to find the
#'   long-term C-factor column when \code{col.Cfactor} is \code{NULL}
#'   (default \code{"rel.Cfac.rotation"}).
#' @param col.df.crops.surf Character or \code{NULL}. Column holding the
#'   cultivated surface of the field (default \code{"area_ha"}). If
#'   \code{NULL}, or if the column is absent, the surface statistics are
#'   omitted and only the field count and C-factor statistics are returned.
#' @param by.management Logical. If \code{TRUE}, the management practice is
#'   added to the grouping, so that each rotation is described separately for
#'   every practice it is farmed under: a rotation practised three ways yields
#'   three rows, one practised a single way yields one. The practice column is
#'   then reported next to the successions. Defaults to \code{FALSE}, one row
#'   per rotation whatever the practice.
#' @param fields.management Optional. The management practice of the fields, as
#'   a path to a CSV file, a data.frame or a named vector - see
#'   \code{\link{get.fields.management}}. Only needed when
#'   \code{by.management = TRUE} and the practice is not already available on
#'   \code{df.rotations}, either as \code{col.management} or as the per-year
#'   succession \code{rotation.[col.management]} that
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
#'   part-way through the window: \code{"last"} (default), \code{"first"} or
#'   \code{"most"} - see \code{\link{add.management.status}}.
#' @param management.default Character. Practice given to the fields that no
#'   source names (default \code{"conventional"}).
#' @param digits.Cfac Integer. Decimal places for the C-factor statistics
#'   (default \code{2}).
#' @param digits.surf Integer. Decimal places for the surface statistics
#'   (default \code{2}).
#' @param digits.pct Integer. Decimal places for the percentage columns
#'   \code{n.field.pct} and \code{surf.pct} (default \code{1}).
#' @param save.dir Character. Directory to save the output CSV to. Defaults to
#'   \code{getwd()} if missing.
#' @param note Character. Optional suffix appended to the output filename.
#' @param save.result Logical. If \code{TRUE}, saves the result to a CSV file
#'   in \code{save.dir}, named
#'   \code{"Cfactor_rotations-statistics_[period]_[incomplete]_[note].csv"}.
#'   \code{[period]} is the range of years covered, recovered from the long-term
#'   C-factor column (e.g. \code{"2021-2025"}); \code{[incomplete]} appears only
#'   when \code{incomplete} is \code{"trim"} or \code{"drop"} (and
#'   \code{detect.pattern = TRUE}), so a trimmed run is not mistaken for the
#'   default one. Default \code{FALSE}.
#' @param return.result Logical. If \code{TRUE} (default), returns the result;
#'   if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character string. The string to use for missing values in the
#'   data (default: \code{"NA"}).
#' @param fileEncoding Character string. If non-empty declares the encoding to
#'   be used on a file (not a connection) so the character data can be
#'   re-encoded as they are written. See \code{\link[base]{file}}.
#' @param verbose Logical. If \code{TRUE} (default), prints how many distinct
#'   rotations were found.
#'
#' @return
#'   A data.frame with one row per distinct crop rotation:
#'   \itemize{
#'     \item the crop rotation itself: the \code{pattern.*} cycles when
#'       \code{detect.pattern = TRUE}, the raw \code{col.rotation}
#'       successions otherwise.
#'     \item \code{n.cycle}: the length of the cycle in years (only when
#'       \code{detect.pattern = TRUE}).
#'     \item \code{n.field}: the number of fields following that rotation, and
#'       \code{n.field.pct}: that count as a percentage of all the fields.
#'     \item \code{surf.total}, \code{surf.pct}, \code{surf.mean},
#'       \code{surf.sd}, \code{surf.median}, \code{surf.q25}, \code{surf.q75}:
#'       the surface it occupies (as a total and as a percentage of the whole
#'       area) and the distribution of the field surfaces, in the unit of
#'       \code{col.df.crops.surf} (omitted if no surface column is available).
#'     \item \code{Cfac.surf.weighted}: the long-term C-factor of the
#'       rotation weighted by the field surfaces (omitted if no surface
#'       column is available).
#'     \item \code{Cfac.mean}, \code{Cfac.sd}, \code{Cfac.median},
#'       \code{Cfac.q25}, \code{Cfac.q75}: the distribution of the long-term
#'       C-factor across those fields, every field weighing alike.
#'     \item \code{top.[crop]}: the crop that recurs most within the rotation,
#'       one column per succession column (e.g. \code{top.crop_code},
#'       \code{top.crop_name}). Ties list every most-frequent crop, in the order
#'       they first appear - so \code{"115 > 131 > 115 > 411"} gives
#'       \code{"115"} and \code{"115 > 131 > 115 > 131 > 411"} gives
#'       \code{"115 > 131"}. Unrecorded years (\code{NA}) are not counted.
#'   }
#'
#'   If \code{return.result = FALSE}, invisibly returns \code{NULL} (the
#'   result is still saved if \code{save.result = TRUE}).
#'
#' @seealso \code{\link{rotations.pattern}},
#'   \code{\link{compute.rotations.Cfactor}}
#'
#' @examples
#' \dontrun{
#' rotations <- compute.rotations.Cfactor(
#'   df.Cfactor        = list(res.2022, res.2023, res.2024, res.2025),
#'   col.df.crops.type = c("crop_code", "crop_name")
#' )
#'
#' stats <- rotations.statistics(
#'   df.rotations = rotations,
#'   save.result  = FALSE
#' )
#'
#' stats[, c("rotation.crop_name", "n.field", "surf.total", "Cfac.mean")]
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
rotations.statistics <- function(
    df.rotations,
    col.rotation             = NULL,
    detect.pattern           = TRUE,
    col.reference            = NULL,
    incomplete               = c("keep", "trim", "drop"),
    sep                      = " > ",
    col.Cfactor              = NULL,
    pattern.Cfactor.rotation = "rel.Cfac.rotation",
    col.df.crops.surf        = "area_ha",
    by.management            = FALSE,
    fields.management        = NULL,
    col.management.id        = "field.id",
    col.management           = "management",
    col.field.id             = "field.id",
    management.rule          = c("last", "first", "most"),
    management.default       = "conventional",
    digits.Cfac              = 2,
    digits.surf              = 2,
    digits.pct               = 1,
    save.dir,
    note,
    save.result              = FALSE,
    return.result            = TRUE,
    fileNA                   = "NA",
    fileEncoding             = "",
    verbose                  = TRUE
) {

  # ----- Input validation -----

  if (is.character(df.rotations)) {
    if (!file.exists(df.rotations)) {
      stop("The file path provided for 'df.rotations' does not exist: ", df.rotations)
    }
    if (verbose) message("Loading 'df.rotations' from path: ", df.rotations)
    # 'check.names = FALSE' keeps headers such as "rel.Cfac.rotation_2022-2025" intact
    df.rotations <- utils::read.csv(df.rotations, check.names = FALSE)

  } else if (!is.data.frame(df.rotations)) {
    stop("'df.rotations' must be a file path (character) or a data.frame.")
  }

  df.rotations <- as.data.frame(df.rotations)

  incomplete <- match.arg(incomplete)

  if (nrow(df.rotations) == 0) {
    stop("'df.rotations' is empty.")
  }


  # ----- The crop succession(s) to group on -----

  # The management practice is not a crop: its succession
  # is kept out of the automatically detected crop successions, so that it
  # never takes part in the cycle recognition below.
  if (is.null(col.rotation)) {
    col.rotation <- setdiff(
      grep("^rotation\\.", names(df.rotations), value = TRUE),
      paste0("rotation.", col.management)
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


  # ----- Organic farming status -----

  # Resolved before the cycle recognition so that it is available whether or
  # not 'detect.pattern' runs.
  if (by.management) {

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

    if (!col.management %in% names(df.rotations)) {
      stop("'by.management = TRUE' but no management practice could be established: '", col.management,
           "' is not a column of 'df.rotations', no 'rotation.", col.management,
           "' succession was found, and 'fields.management' was not provided.")
    }
  }


  # ----- Recognise the underlying cycle of each succession -----

  # Two fields following the same rotation but observed from a different year
  # of the cycle have different successions, and would otherwise be counted as
  # two rotations. 'rotations.pattern()' reduces both to the same cycle.
  col.n.cycle <- NULL

  if (detect.pattern) {

    df.rotations <- fieldcoveR::rotations.pattern(
      df.rotations  = df.rotations,
      col.rotation  = col.rotation,
      col.reference = col.reference,
      sep           = sep,
      prefix        = "pattern.",
      incomplete    = incomplete,
      col.management   = col.management,
      # the field-level patterns are an intermediate here: only the statistics
      # below are saved. Call 'rotations.pattern()' directly to keep them.
      save.result   = FALSE,
      return.result = TRUE,
      verbose       = verbose
    )

    # group on the recognised cycles rather than on the raw successions
    col.rotation <- paste0("pattern.", col.rotation)
    col.n.cycle  <- "n.cycle"
  }


  # ----- Split by management practice (optional) -----

  # Adding the practice to the grouping key splits each rotation into the
  # groups of fields farming it each way: a rotation practised three ways
  # yields three rows, one practised a single way yields one.
  col.group <- if (by.management) { c(col.rotation, col.management) } else { col.rotation }


  # ----- The long-term C-factor -----

  if (is.null(col.Cfactor)) {

    hits <- names(df.rotations)[startsWith(names(df.rotations), pattern.Cfactor.rotation)]

    if (length(hits) == 0) {
      stop("No long-term C-factor column starting with '", pattern.Cfactor.rotation,
           "' in 'df.rotations'. Available columns: ",
           paste(names(df.rotations), collapse = ", "),
           "\n See 'col.Cfactor' and 'pattern.Cfactor.rotation'.")
    }
    if (length(hits) > 1) {
      stop("Several columns start with '", pattern.Cfactor.rotation, "' in 'df.rotations': ",
           paste(hits, collapse = ", "), "\n Name the right one through 'col.Cfactor'.")
    }

    col.Cfactor <- hits

  } else if (!col.Cfactor %in% names(df.rotations)) {
    stop("'col.Cfactor' ('", col.Cfactor, "') was not found in 'df.rotations'. Available columns: ",
         paste(names(df.rotations), collapse = ", "))
  }


  # ----- The cultivated surface (optional) -----

  has.surface <- !is.null(col.df.crops.surf) && col.df.crops.surf %in% names(df.rotations)

  if (!is.null(col.df.crops.surf) && !has.surface && verbose) {
    message("No '", col.df.crops.surf, "' column in 'df.rotations': ",
            "the surface statistics are not computed.")
  }


  # ----- Group the fields by their crop succession -----

  keys <- df.rotations[col.group]
  keys[] <- lapply(keys, as.character)

  # a single key per distinct succession, kept in first-appearance order
  key.id  <- do.call(paste, c(keys, sep = "\r"))
  key.lvl <- unique(key.id)

  Cfactor <- suppressWarnings(as.numeric(df.rotations[[col.Cfactor]]))
  surface <- if (has.surface) suppressWarnings(as.numeric(df.rotations[[col.df.crops.surf]])) else NULL


  # ----- Describe each rotation -----

  # quantile() returns a named vector; unname() keeps the output tidy
  quart <- function(x, p) {
    x <- x[!is.na(x)]
    if (length(x) == 0) return(NA_real_)
    return(unname(stats::quantile(x, probs = p, na.rm = TRUE)))
  }

  # Totals of the whole area, so each rotation can be given as a share of it.
  # The field count sums back to 100 %; the surface share leaves out the
  # fields with no recorded surface, exactly as 'surf.total' does.
  total.fields  <- nrow(df.rotations)
  total.surface <- if (has.surface) sum(surface, na.rm = TRUE) else NA_real_

  # The crop that recurs most within a rotation. Ties are all reported, in the
  # order they first appear (e.g. "115 > 131 > 115 > 131 > 411" -> "115 > 131").
  # Unrecorded years ("NA") are not crops and are left out of the count.
  most.frequent.crop <- function(rotation) {
    crops <- trimws(strsplit(as.character(rotation), sep, fixed = TRUE)[[1]])
    crops <- crops[!is.na(crops) & crops != "" & crops != "NA"]
    if (length(crops) == 0) { return(NA_character_) }
    counts <- table(crops)
    top    <- names(counts)[counts == max(counts)]
    top    <- top[order(match(top, crops))]   # first-appearance order, not alphabetical
    paste(top, collapse = sep)
  }
  # e.g. "pattern.rotation.crop_code" / "rotation.crop_code" -> "top.crop_code"
  col.top <- stats::setNames(
    paste0("top.", sub("^(pattern\\.)?rotation\\.", "", col.rotation)),
    col.rotation
  )

  stats.rows <- lapply(key.lvl, function(k) {

    idx <- which(key.id == k)

    # taken from the source table rather than from 'keys', which was coerced
    # to character to build the grouping key: the practice keeps its own type
    row <- df.rotations[idx[[1]], col.group, drop = FALSE]
    row.names(row) <- NULL

    if (!is.null(col.n.cycle)) {
      # a property of the cycle itself, so identical across the group
      row[["n.cycle"]] <- df.rotations[[col.n.cycle]][[idx[[1]]]]
    }

    row[["n.field"]]     <- length(idx)
    row[["n.field.pct"]] <- round(100 * length(idx) / total.fields, digits = digits.pct)

    if (has.surface) {
      s <- surface[idx]
      surf.total <- sum(s, na.rm = TRUE)
      row[["surf.total"]]  <- round(surf.total,                 digits = digits.surf)
      row[["surf.pct"]]    <- if (isTRUE(total.surface > 0)) {
        round(100 * surf.total / total.surface, digits = digits.pct)
      } else { NA_real_ }
      row[["surf.mean"]]   <- round(mean(s, na.rm = TRUE),      digits = digits.surf)
      row[["surf.sd"]]     <- round(stats::sd(s, na.rm = TRUE), digits = digits.surf)
      row[["surf.median"]] <- round(quart(s, 0.50),             digits = digits.surf)
      row[["surf.q25"]]    <- round(quart(s, 0.25),             digits = digits.surf)
      row[["surf.q75"]]    <- round(quart(s, 0.75),             digits = digits.surf)
    }

    cf <- Cfactor[idx]

    if (has.surface) {
      # Surface-weighted mean: each field weighs as much as the area it
      # covers, so a rotation held by one large field is not summarised as if
      # it were a small one. Fields with no C-factor, or no surface, are left
      # out of both the numerator and the denominator.
      w  <- surface[idx]
      ok <- !is.na(cf) & !is.na(w)

      row[["Cfac.surf.weighted"]] <- if (any(ok) && sum(w[ok]) > 0) {
        round(sum(cf[ok] * w[ok]) / sum(w[ok]), digits = digits.Cfac)
      } else {
        NA_real_
      }
    }

    row[["Cfac.mean"]]       <- round(mean(cf, na.rm = TRUE),      digits = digits.Cfac)
    row[["Cfac.sd"]]         <- round(stats::sd(cf, na.rm = TRUE), digits = digits.Cfac)
    row[["Cfac.median"]]     <- round(quart(cf, 0.50),             digits = digits.Cfac)
    row[["Cfac.q25"]]        <- round(quart(cf, 0.25),             digits = digits.Cfac)
    row[["Cfac.q75"]]        <- round(quart(cf, 0.75),             digits = digits.Cfac)
    row[["Cfac.cumulated"]]  <- round(sum(cf, na.rm = TRUE),       digits = digits.Cfac)

    # The most frequent crop of the rotation, one column per succession column
    # (so codes and names stay in step), appended last.
    for (cc in col.rotation) {
      row[[col.top[[cc]]]] <- most.frequent.crop(row[[cc]])
    }

    return(row)
  })

  result <- do.call(rbind, stats.rows)

  # 'mean()' of an all-NA group returns NaN, which is only noise here.
  # 'is.double()' and not 'is.numeric()': NaN cannot occur in an integer
  # vector, and assigning NA_real_ into one would silently turn the counts
  # ('n.field', 'n.cycle') into doubles.
  result[] <- lapply(result, function(x) { if (is.double(x)) x[is.nan(x)] <- NA_real_; x })

  # Move the 'top.*' crop columns to sit right after the rotation (pattern)
  # columns they summarise, rather than at the far right of the table.
  top.cols <- unname(col.top)
  others   <- setdiff(names(result), top.cols)
  after    <- match(col.rotation[[length(col.rotation)]], others)
  result   <- result[, append(others, top.cols, after = after), drop = FALSE]

  # most widespread rotations first
  ord <- order(
    -result[["n.field"]],
    if (has.surface) -result[["surf.total"]] else rep(0, nrow(result))
  )
  result <- result[ord, , drop = FALSE]
  row.names(result) <- NULL

  if (verbose) {
    message(
      nrow(result), " distinct rotation(s) across ", nrow(df.rotations), " field(s)",
      if (has.surface) paste0(", ", round(sum(surface, na.rm = TRUE), digits.surf), " in total surface.") else "."
    )
  }


  # ----- Save -----

  if (save.result) {

    if (missing(save.dir)) {
      save.dir <- getwd()
    } else if (!dir.exists(save.dir)) {
      stop("'save.dir' do not exists")
    }

    base.name <- "Cfactor_rotations-statistics"

    # The period covered is carried by the long-term C-factor column, named
    # "[pattern.Cfactor.rotation]_[period]" by 'compute.rotations.Cfactor()'
    # (e.g. "rel.Cfac.rotation_2021-2025"). Recover it so the file name states
    # the years it describes; take a "YYYY-YYYY" (or a lone "YYYY") token, so an
    # unusually named 'col.Cfactor' does not put stray text in the file name.
    period <- regmatches(col.Cfactor, regexpr("[0-9]{4}(-[0-9]{4})?", col.Cfactor))
    if (length(period) == 1 && nzchar(period)) {
      base.name <- paste(base.name, period, sep = "_")
    }

    # Record how the unrecorded years were handled, when they were - so a
    # trimmed run is not mistaken for the default one on disk.
    if (detect.pattern && incomplete != "keep") {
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
