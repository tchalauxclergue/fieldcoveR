#' Find Row(s) in a Reference Table Matching a Set of Column-Value Pairs
#'
#' Filters \code{data} to the row(s) where every column in \code{columns}
#' equals its corresponding entry in \code{values} (logical AND across all
#' pairs). Used throughout the package to look up a crop's reference row in
#' dictionary/phenology/SLR/C-factor tables.
#'
#' @param data A data.frame containing the reference table.
#' @param columns Character vector of column names in \code{data} to filter on.
#' @param values Vector of values to match, one per entry in \code{columns}
#'   (same order).
#' @param single.mode Logical. If \code{TRUE} (default), stops with an error
#'   when more than one row matches. If \code{FALSE}, all matching rows are
#'   returned.
#' @param ignore.no.match Logical. If \code{FALSE} (default), stops with an
#'   error when no row matches. If \code{TRUE}, returns \code{NULL} instead.
#'
#' @return A data.frame of the matching row(s), or \code{NULL} if no row
#'   matches and \code{ignore.no.match = TRUE}.
#'
#' @examples
#' ref.table <- data.frame(
#'   Group    = c("Small grain", "Small grain", "Broad leaf"),
#'   Category = c("Fall cereals", "Fall cereals", "Legume"),
#'   Crop     = c("Wheat", "Barley", "Soybean")
#' )
#'
#' crop.finder(
#'   data    = ref.table,
#'   columns = c("Group", "Category", "Crop"),
#'   values  = c("Small grain", "Fall cereals", "Wheat")
#' )
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
crop.finder <- function(
    data,
    columns,
    values,
    single.mode = TRUE,
    ignore.no.match = FALSE
){

  # ----------- Input validation -----------

  if (!is.data.frame(data)) {
    stop("'data' must be a data frame.")
  }

  if (!is.character(columns)) {
    stop("'columns' must be a character vector of column names.")
  }

  if (length(columns) != length(values)) {
    stop("'columns' and 'values' must have the same length.")
  }

  # Check that all specified columns exist in the data frame
  missing.cols <- setdiff(columns, names(data))
  if (length(missing.cols) > 0) {
    stop(
      "The following columns are not found in 'data': ",
      paste(missing.cols, collapse = ", ")
    )
  }


  # ----------- Row filtering -----------

  # Start with a logical vector selecting all rows
  row.mask <- rep(TRUE, nrow(data))

  for (i in seq_along(columns)) {
    row.mask <- row.mask & (data[[columns[i]]] == values[i])
  }

  matched.rows <- data[row.mask, , drop = FALSE]

  # row.names(matched.rows) <- seq(1, to = nrow(matched.rows), by = 1)
  row.names(matched.rows) <- NULL

  # ----------- Result validation -----------

  if (nrow(matched.rows) == 0) {

    if (ignore.no.match) {
      matched.rows <- NULL
    } else {
      stop(
        "No row found matching the following criteria:\n",
        paste(columns, values, sep = " = ", collapse = "\n")
      )
    }
  } else if (single.mode && nrow(matched.rows) > 1) {
    stop(
      nrow(matched.rows), " rows found matching the following criteria:\n",
      paste(columns, values, sep = " = ", collapse = "\n"),
      "\nThe combination of 'parameters' and 'values' must identify a unique row."
    )
  }

  ## ----------- Return results -----------

  return(matched.rows)
}
