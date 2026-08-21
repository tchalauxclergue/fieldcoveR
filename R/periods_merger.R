#' Merge Per-Field "harvest"/"preparation" Period Rows into a Single Row
#'
#' @description
#' For each field in \code{df}, merges the row computed for the
#' \code{"harvest"}-focused period with the row computed for the
#' \code{"preparation"}-focused period into a single row: values from the
#' \code{"harvest"} row are used up to the point where the
#' \code{"preparation"} row's values first differ from \code{transition.val},
#' after which the \code{"preparation"} row's values are used. Fields with
#' only one of the two periods are returned unmodified.
#'
#' If the \code{"harvest"} row has no resolution-wise breakdown at all (i.e.
#' its \code{col.values} are all \code{NA} - a cover crop or a crop only
#' matched to an annual reference C-factor), its annual C-factor already
#' represents the whole year: it is returned unchanged, and the
#' \code{"preparation"} row is not merged in.
#'
#' @details
#' \strong{Identity of the two crops.} The merged row is built on the
#' \code{"harvest"} row, so its \code{main.*} columns (as produced by
#' \code{\link{simplify.fields.Cfactor}} from \code{col.df.crops.type})
#' describe the crop harvested during the year. The crop that follows it -
#' sown in the autumn and harvested the next year - is the one described by
#' the \code{"preparation"} row: its \code{main.*} columns are copied next to
#' them as \code{main.following.*}, so that a merged row names both crops of
#' the rotation. Fields with no \code{"preparation"} row get \code{NA} there.
#'
#' @param df data.frame, or a list of data.frames/rows to be row-bound first.
#' @param field.id Character. Column name in \code{df} identifying the field.
#' @param col.values Character vector. Column names of the resolution-wise
#'   values to merge (e.g. the per-period C-factor columns).
#' @param col.value.annual Character. Column name to store the recomputed
#'   annual total (sum of the merged \code{col.values}) in the merged row.
#' @param col.period.focus Character. Column name in \code{df} indicating
#'   which period a row represents (values matched against \code{periods}).
#' @param periods Character vector of length 2: \code{c(period1.period, period2.period)}
#'   values of \code{col.period.focus} identifying the "harvest" and
#'   "preparation" rows respectively (default \code{c("harvest", "preparation")}).
#' @param col.main Character vector or \code{NULL}. Columns describing the
#'   dominant crop, copied from the \code{"preparation"} row into
#'   \code{main.following.*} columns (see \sQuote{Details}). If \code{NULL}
#'   (default), every column of \code{df} whose name starts with
#'   \code{"main."} is used. Pass \code{character(0)} to skip the step.
#' @param transition.val Numeric. Value in the "preparation" row's
#'   \code{col.values} below/at which the "harvest" row's values are kept
#'   (default \code{0}).
#' @param digits.Cfac Integer. Currently unused (reserved for rounding the
#'   merged values, default \code{2}).
#' @param save.dir Character. Directory to save output CSV files and cache
#'   rasters to. Defaults to \code{getwd()} if missing.
#' @param note Character. Optional suffix appended to output filenames.
#' @param year Numeric or Character. Optional suffix appended to output filenames.
#' @param save.result Logical. If \code{TRUE} (default), saves the merged
#'   table to a CSV file in \code{save.dir}.
#' @param return.result Logical. If \code{TRUE} (default), returns results as
#'   a list; if \code{FALSE}, returns \code{invisible(NULL)}.
#' @param fileNA Character string. The string to use for missing values in
#'   the data (default: \code{"NA"})
#' @param fileEncoding Character string. if non-empty declares the encoding
#'   to be used on a file (not a connection) so the character data can be
#'   re-encoded as they are written. See \code{\link[base]{file}}.
#' @return
#'   A data.frame with one row per field: the merged row where both periods
#'   were available, or the original row where only one period was available.
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
periods.merger <- function(
    df,
    field.id,
    col.values,
    col.value.annual,
    col.period.focus,
    periods           = c("harvest", "preparation"),
    col.main          = NULL,
    transition.val    = 0,
    digits.Cfac       = 2,
    save.dir,
    note,
    year,
    save.result       = TRUE,
    return.result     = TRUE,
    fileNA            = "NA",
    fileEncoding      = ""
) {

  # If df is a list, merge elements by rows
  if (is.list(df) && !is.data.frame(df)) {
    df <- do.call(rbind, df)
    rownames(df) <- NULL
  }

  # Convert to data frame
  df <- as.data.frame(df)

  # Group by Field.ID and process each field
  merged.results <- lapply(unique(df[[field.id]]), function(fid) {

    # Subset data for this field
    field.data <- df[df[[field.id]] == fid, ]

    # Separate end and start periods
    row.period1 <- field.data[field.data[[col.period.focus]] == periods[[1]], ]
    row.period2 <- field.data[field.data[[col.period.focus]] == periods[[2]], ]

    # Check if both rows exist
    if (nrow(row.period1) == 0 | nrow(row.period2) == 0) {
      return(field.data)  # Return as-is if incomplete
    }

    # Convert C factor col.values to numeric for comparison
    values.period1 <- as.numeric(row.period1[1, col.values])
    values.period2 <- as.numeric(row.period2[1, col.values])

    # If the "harvest"-focus row has no resolution-wise breakdown at all
    # (e.g. a cover crop or a crop only matched to an annual reference
    # C-factor), and its does have a annual C-factor value for the whole year:
    # keep it as-is and do not merge in the "preparation" period's values.
    if ( all(is.na(c(values.period1))) && !all(is.na(row.period1[1, col.value.annual])) ) {
        return(row.period1)
    }

    # Find first index where start_values becomes non-zero
    transition.index <- which(values.period2 != transition.val)[1]

    # Create merged row
    if (is.na(transition.index)) {
      # If start period has no non-zero values, use all end period values
      values.merged <- values.period1
    } else {
      # Use end values until transition, then start values
      values.merged <- values.period1
      values.merged[transition.index:length(values.merged)] <- values.period2[transition.index:length(values.period2)]
    }

    # Create result row (using end_row as base)
    result.row <- row.period1
    result.row[1, col.values] <- values.merged
    result.row[[col.period.focus]] <- "merged_fields"  # Optional: mark as merged

    # Calculate new annual
    result.row[[col.value.annual]] <- sum(result.row[col.values], na.rm = TRUE)

    return(result.row)
  })

  # Combine all fields
  final.result <- do.call(rbind, merged.results)
  rownames(final.result) <- NULL


  # ----- Identity of the following crop -----

  # The merged row is built on the "harvest" row, so its 'main.*' columns
  # describe the crop harvested during the year. The crop that follows it -
  # sown in the autumn and harvested the next year - is the one described by
  # the "preparation" row, and is carried over here as 'main.following.*'.
  # This is done after the row-binding above rather than inside it, so that
  # every field ends up with the same columns whichever branch produced it.
  if (is.null(col.main)) {
    col.main <- grep("^main\\.", names(df), value = TRUE)
  }
  col.main <- intersect(col.main, names(final.result))

  if (length(col.main) > 0) {

    following <- df[df[[col.period.focus]] == periods[[2]], c(field.id, col.main), drop = FALSE]
    following <- following[!duplicated(following[[field.id]]), , drop = FALSE]

    col.following <- paste0("main.following.", sub("^main\\.", "", col.main))
    names(following) <- c(field.id, col.following)

    # fields with no "preparation" row get NA
    idx <- match(final.result[[field.id]], following[[field.id]])
    final.result[col.following] <- following[idx, col.following, drop = FALSE]

    # keep them next to the 'main.*' columns they mirror
    other.cols <- setdiff(names(final.result), col.following)
    after      <- max(match(col.main, other.cols), na.rm = TRUE)

    final.result <- final.result[c(
      other.cols[seq_len(after)],
      col.following,
      other.cols[-seq_len(after)]
    )]

    rownames(final.result) <- NULL
  }

  if (save.result) {
    if (!missing(save.dir)) {
      file.name <- "Cfactor"
      if (!missing(year)) {
        file.name <- paste(file.name, year, sep = "_")
      }
      file.name <- paste(file.name, "merged_fields", sep = "_")
      if (!missing(note)) {
        file.name <- paste(file.name, note, sep = "_")
      }

      utils::write.csv(
        x = final.result,
        file = file.path(save.dir, paste0(file.name, ".csv")),
        row.names = FALSE,
        na = fileNA,
        fileEncoding = fileEncoding
      )
    }
  }

  if (return.result) {
    to.return <- final.result
  } else {
    to.return <- invisible(NULL)
  }
  return(to.return)
}

