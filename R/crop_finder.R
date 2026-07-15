#' Find a row in a data frame based on multiple column-value pairs
#'
#' @param data A data frame containing the reference table.
#' @param columns A character vector of column names to filter on.
#' @param values A vector of values corresponding to each column in \code{parameters}.
#' @param single.mode A logical value indicating whether the function should
#'   enforce that only one row is returned. If \code{TRUE} (default), the
#'   function stops with an error when zero or more than one row matches the
#'   specified criteria. If \code{FALSE}, the function returns all matching
#'   rows without restriction, though it still stops if no row is found.
#' @param ignore.no.match A logical value allowing the function to return
#'   \code{NULL} if no matching row was find. If \code{TRUE} (default),
#'   the function stops I no matching row was find.
#'
#' @return A single-row or multiple-row data frame matching all the specified column-value pairs.
#'
#' @details
#' The function performs a strict match: all column-value pairs must be satisfied
#' simultaneously (logical AND). If no row or more than one row is found, the
#' function stops with an informative error message.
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
    stop("`data` must be a data frame.")
  }

  if (!is.character(columns)) {
    stop("`columns` must be a character vector of column names.")
  }

  if (length(columns) != length(values)) {
    stop("`columns` and `values` must have the same length.")
  }

  # Check that all specified columns exist in the data frame
  missing.cols <- setdiff(columns, names(data))
  if (length(missing.cols) > 0) {
    stop(
      "The following columns are not found in `data`: ",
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
      "\nThe combination of `parameters` and `values` must identify a unique row."
    )
  }

  ## ----------- Return results -----------

  return(matched.rows)
}
