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
#' @param df data.frame, or a list of data.frames/rows to be row-bound first.
#' @param field.id Character. Column name in \code{df} identifying the field.
#' @param col.values Character vector. Column names of the resolution-wise
#'   values to merge (e.g. the per-period C-factor columns).
#' @param col.period.focus Character. Column name in \code{df} indicating
#'   which period a row represents (values matched against \code{periods}).
#' @param periods Character vector of length 2: \code{c(end.period, start.period)}
#'   values of \code{col.period.focus} identifying the "harvest" and
#'   "preparation" rows respectively (default \code{c("harvest", "preparation")}).
#' @param col.value.annual Character. Column name to store the recomputed
#'   annual total (sum of the merged \code{col.values}) in the merged row.
#' @param transition.val Numeric. Value in the "preparation" row's
#'   \code{col.values} below/at which the "harvest" row's values are kept
#'   (default \code{0}).
#' @param digits.Cfac Integer. Currently unused (reserved for rounding the
#'   merged values, default \code{2}).
#'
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
    col.period.focus,
    periods           = c("harvest", "preparation"),
    col.value.annual,
    transition.val    = 0,
    digits.Cfac       = 2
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
    end.row <- field.data[field.data[[col.period.focus]] == periods[[1]], ]
    start.row <- field.data[field.data[[col.period.focus]] == periods[[2]], ]

    # Check if both rows exist
    if (nrow(end.row) == 0 | nrow(start.row) == 0) {
      return(field.data)  # Return as-is if incomplete
    }

    # Convert C factor col.values to numeric for comparison
    values.end <- as.numeric(end.row[1, col.values])
    values.start <- as.numeric(start.row[1, col.values])

    # If the "harvest"-focus row has no resolution-wise breakdown at all
    # (e.g. a cover crop or a crop only matched to an annual reference
    # C-factor), its annual C-factor already represents the whole year:
    # keep it as-is and do not merge in the "preparation" period's values.
    if (all(is.na(values.end))) {
      return(end.row)
    }

    # Find first index where start_values becomes non-zero
    transition.index <- which(values.start != transition.val)[1]

    # Create merged row
    if (is.na(transition.index)) {
      # If start period has no non-zero values, use all end period values
      values.merged <- values.end
    } else {
      # Use end values until transition, then start values
      values.merged <- values.end
      values.merged[transition.index:length(values.merged)] <- values.start[transition.index:length(values.start)]
    }

    # Create result row (using end_row as base)
    result.row <- end.row
    result.row[1, col.values] <- values.merged
    result.row[[col.period.focus]] <- "merged"  # Optional: mark as merged

    # Calculate new annual
    result.row[[col.value.annual]] <- sum(result.row[col.values], na.rm = TRUE)

    return(result.row)
  })

  # Combine all fields
  final.result <- do.call(rbind, merged.results)
  rownames(final.result) <- NULL

  return(final.result)
}
