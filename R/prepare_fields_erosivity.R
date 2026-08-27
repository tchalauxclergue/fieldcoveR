#' Prepare a user-supplied erosivity table for all fields
#'
#' @description
#' Table-based counterpart to \code{\link{get.fields.erosivity}}: instead of
#' extracting period-wise rainfall erosivity from rasters, validates and
#' reshapes an already-tabulated erosivity data.frame (or CSV file) into the
#' exact same structure - one row per field, one column per period of
#' \code{year} at \code{resolution}.
#'
#' @details
#' \code{df.erosivity} must hold one row per field: a field-identifier column
#' (\code{col.df.erosivity.id}) plus one column per period, whose values are
#' that field's erosivity for that period.
#'
#' \strong{Period column names} are matched leniently against the canonical
#' labels produced by \code{\link{period.labeller}} (e.g. \code{"2018-01"} ...
#' \code{"2018-12"} for a monthly resolution): any non-digit characters are
#' treated as separators and leading zeros are ignored, so \code{"2018_01"},
#' \code{"2018-1"} and \code{"X2018.01"} (what \code{\link[utils]{read.csv}}
#' produces from a \code{"2018-01"} header) all match the same period. Every
#' expected period must be present, otherwise the function stops and lists the
#' missing ones.
#'
#' \strong{Missing fields:} if some of \code{field.ids} have no row in
#' \code{df.erosivity}, they are returned as \code{NA} and a warning lists
#' them - consistent with how \code{\link{compute.fields.Cfactor}} keeps going
#' rather than aborting the whole batch. If \emph{none} of them match, the
#' function stops instead (usually a wrong \code{col.df.erosivity.id}).
#'
#' @param df.erosivity data.frame, or a CSV file path, with one row per field
#'   and one column per period (plus the field-identifier column).
#' @param col.df.erosivity.id Character. Column name in \code{df.erosivity}
#'   holding the field identifiers.
#' @param field.ids Vector of field identifiers to return, in the desired row
#'   order. If \code{NULL} (default), every row of \code{df.erosivity} is
#'   returned, in its original order.
#' @param year Single numeric. Year the erosivity values span.
#' @param resolution Character. Temporal resolution of the period columns, one
#'   of \code{"day"}, \code{"week"}, \code{"2-week"}, \code{"month"},
#'   \code{"2-month"}, \code{"3-month"}, \code{"4-month"}, \code{"6-month"},
#'   or \code{"year"}. Matched via \code{match.arg()}.
#' @param raster.digits Integer. Decimal places to round the erosivity values
#'   to (default \code{0}). Named for consistency with
#'   \code{\link{get.fields.erosivity}}.
#' @param verbose Logical. If \code{TRUE} (default), prints loading/summary
#'   messages.
#'
#' @return A data.frame with one row per field (row names are the field IDs)
#'   and one column per period, named with the period labels from
#'   \code{\link{period.labeller}} - the same structure returned by
#'   \code{\link{get.fields.erosivity}}.
#'
#' @seealso \code{\link{get.fields.erosivity}},
#'   \code{\link{get.fields.erosivity.parallel}},
#'   \code{\link{period.labeller}}, \code{\link{compute.fields.Cfactor}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
prepare.fields.erosivity <- function(
    df.erosivity,
    col.df.erosivity.id,
    field.ids     = NULL,
    year,
    resolution    = c("day", "week", "2-week", "month", "2-month", "3-month", "4-month", "6-month", "year"),
    raster.digits = 0,
    verbose       = TRUE
){

  # ----- Input validation -----

  resolution <- match.arg(resolution)

  if (is.character(df.erosivity)) {
    if (!file.exists(df.erosivity)) {
      stop("The file path provided for 'df.erosivity' does not exist: ", df.erosivity)
    }
    if (verbose) message("Loading 'df.erosivity' from path: ", df.erosivity)
    # 'check.names = FALSE' keeps period headers such as "2018-01" intact
    # (they would otherwise become "X2018.01").
    df.erosivity <- utils::read.csv(df.erosivity, check.names = FALSE)

  } else if (!is.data.frame(df.erosivity)) {
    stop("'df.erosivity' must be a file path (character) or a data.frame.")
  }

  if (!col.df.erosivity.id %in% names(df.erosivity)) {
    stop("'col.df.erosivity.id' ('", col.df.erosivity.id, "') was not found in 'df.erosivity'. Available columns: ",
         paste(names(df.erosivity), collapse = ", "))
  }

  table.ids <- as.character(df.erosivity[[col.df.erosivity.id]])

  if (anyDuplicated(table.ids)) {
    dup.ids <- unique(table.ids[duplicated(table.ids)])
    stop("Duplicated field IDs detected in 'df.erosivity':\n",
         '   > c("', paste(dup.ids, collapse = '", "'), '")',
         "\n 'df.erosivity' must have exactly one row per field.")
  }


  # ----- Match the period columns -----

  expected.labels <- fieldcoveR::period.labeller(
    year       = year,
    resolution = resolution,
    type       = "unique"
  )

  # Lenient label matching: treat any run of non-digits as a separator and
  # drop leading zeros, so "2018-01", "2018_01", "2018-1" and "X2018.01" all
  # resolve to the same period.
  normalise.label <- function(x) {
    x <- gsub("[^0-9]+", "-", as.character(x))
    x <- gsub("^-|-$", "", x)
    x <- gsub("(^|-)0+(\\d)", "\\1\\2", x)
    return(x)
  }

  value.cols <- setdiff(names(df.erosivity), col.df.erosivity.id)

  if (length(value.cols) == 0) {
    stop("'df.erosivity' has no period column besides '", col.df.erosivity.id, "'.")
  }

  norm.value.cols <- normalise.label(value.cols)

  if (anyDuplicated(norm.value.cols)) {
    dup.cols <- unique(norm.value.cols[duplicated(norm.value.cols)])
    stop("Several columns of 'df.erosivity' refer to the same period (after ignoring separators and leading zeros): ",
         paste(value.cols[norm.value.cols %in% dup.cols], collapse = ", "))
  }

  col.idx <- match(normalise.label(expected.labels), norm.value.cols)

  if (anyNA(col.idx)) {
    stop(
      "'df.erosivity' is missing ", sum(is.na(col.idx)), " of the ", length(expected.labels),
      " period(s) expected for ", year, " at the '", resolution, "' resolution:\n",
      '   > c("', paste(expected.labels[is.na(col.idx)], collapse = '", "'), '")\n',
      "  Found columns: ", paste(value.cols, collapse = ", ")
    )
  }


  # ----- Align the rows on the requested field IDs -----

  if (is.null(field.ids)) {
    field.ids <- table.ids
    row.idx   <- seq_along(table.ids)

  } else {
    field.ids <- as.character(field.ids)
    row.idx   <- match(field.ids, table.ids)

    n.unmatched <- sum(is.na(row.idx))

    if (n.unmatched == length(field.ids)) {
      stop("None of the ", length(field.ids), " field ID(s) were found in 'df.erosivity[[\"",
           col.df.erosivity.id, "\"]]' - check that 'col.df.erosivity.id' points to the right column.")
    }

    if (n.unmatched > 0) {
      warning(
        "No erosivity information for field IDs:\n",
        '     > c("', paste(field.ids[is.na(row.idx)], collapse = '", "'), '")\n',
        "  NA erosivity returned for ", n.unmatched, " field(s) [",
        round(n.unmatched / length(field.ids) * 100, 0), "%]"
      )
    }
  }


  # ----- Build the canonical field x period table -----

  val.ero <- df.erosivity[row.idx, value.cols[col.idx], drop = FALSE]

  val.ero[] <- lapply(val.ero, function(x) suppressWarnings(as.numeric(as.character(x))))

  n.not.numeric <- sum(is.na(val.ero)) - (sum(is.na(row.idx)) * length(expected.labels))

  if (n.not.numeric > 0) {
    warning(n.not.numeric, " erosivity value(s) in 'df.erosivity' are missing or could not be read as numeric, and were set to NA.")
  }

  val.ero <- round(val.ero, digits = raster.digits)

  names(val.ero)     <- expected.labels
  row.names(val.ero) <- field.ids

  if (verbose) {
    message("Erosivity table prepared for ", length(field.ids), " field(s) over ",
            length(expected.labels), " '", resolution, "' period(s) of ", year, ".")
  }

  return(val.ero)
}
