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
#' @param digits.Cfac Integer. Decimal places for the C-factor statistics
#'   (default \code{2}).
#' @param digits.surf Integer. Decimal places for the surface statistics
#'   (default \code{2}).
#' @param save.dir Character. Directory to save the output CSV to. Defaults to
#'   \code{getwd()} if missing.
#' @param note Character. Optional suffix appended to the output filename.
#' @param save.result Logical. If \code{TRUE}, saves the result to a
#'   CSV file in \code{save.dir} (default \code{FALSE}).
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
#'     \item \code{n.field}: the number of fields following that rotation.
#'     \item \code{surf.total}, \code{surf.mean}, \code{surf.sd},
#'       \code{surf.median}, \code{surf.q25}, \code{surf.q75}: the surface it
#'       occupies and the distribution of the field surfaces, in the unit of
#'       \code{col.df.crops.surf} (omitted if no surface column is available).
#'     \item \code{Cfac.surf.weighted}: the long-term C-factor of the
#'       rotation weighted by the field surfaces (omitted if no surface
#'       column is available).
#'     \item \code{Cfac.mean}, \code{Cfac.sd}, \code{Cfac.median},
#'       \code{Cfac.q25}, \code{Cfac.q75}: the distribution of the long-term
#'       C-factor across those fields, every field weighing alike.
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
    sep                      = " > ",
    col.Cfactor              = NULL,
    pattern.Cfactor.rotation = "rel.Cfac.rotation",
    col.df.crops.surf        = "area_ha",
    digits.Cfac              = 2,
    digits.surf              = 2,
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

  if (nrow(df.rotations) == 0) {
    stop("'df.rotations' is empty.")
  }


  # ----- The crop succession(s) to group on -----

  if (is.null(col.rotation)) {
    col.rotation <- grep("^rotation\\.", names(df.rotations), value = TRUE)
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

  keys <- df.rotations[col.rotation]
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

  stats.rows <- lapply(key.lvl, function(k) {

    idx <- which(key.id == k)

    row <- keys[idx[[1]], , drop = FALSE]
    row.names(row) <- NULL

    if (!is.null(col.n.cycle)) {
      # a property of the cycle itself, so identical across the group
      row[["n.cycle"]] <- df.rotations[[col.n.cycle]][[idx[[1]]]]
    }

    row[["n.field"]] <- length(idx)

    if (has.surface) {
      s <- surface[idx]
      row[["surf.total"]]  <- round(sum(s, na.rm = TRUE),       digits = digits.surf)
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

    return(row)
  })

  result <- do.call(rbind, stats.rows)

  # 'mean()' of an all-NA group returns NaN, which is only noise here
  result[] <- lapply(result, function(x) { if (is.numeric(x)) x[is.nan(x)] <- NA_real_; x })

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
