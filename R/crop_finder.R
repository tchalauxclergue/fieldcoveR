#' Crop finder
#'
#' @description
#' Identifies a single row in a data frame that matches specified crop
#' identification criteria across multiple columns. Used internally to locate
#' crop-specific parameters in reference tables.
#'
#' @param data A data frame containing crop information (reference table).
#' @param data.cols Character vector of column names in \code{data} to use
#'   for matching. Order must correspond to \code{crop}.
#' @param crop Vector of values to match against columns specified in
#'   \code{data.cols}. Must have same length as \code{data.cols}.
#'
#' @return Integer scalar: the row index in \code{data} that uniquely matches
#'   all criteria.
#'
#' @details
#' The function finds rows matching ALL specified criteria (intersection) and
#' validates that exactly one row matches. Stops with an error if no match or
#' multiple matches are found.
#'
#' @examples
#' # Create example crop database
#' crop_db <- data.frame(
#'   Category = c("Cereal", "Cereal", "Legume"),
#'   Crop = c("Wheat", "Barley", "Soybean"),
#'   Duration = c(180, 160, 120)
#' )
#'
#' # Find wheat using multiple criteria
#' row_idx <- crop.finder(
#'   data = crop_db,
#'   data.cols = c("Category", "Crop"),
#'   crop = c("Cereal", "Wheat")
#' )
#' # Returns: 1
#'
#' crop_db[row_idx, "Duration"]
#' # Returns: 180
#'
#' \dontrun{
#' # Error: No match
#' crop.finder(crop_db, "Crop", "Corn")
#' # Error: No matching lines found ('Crop' = 'Corn')
#'
#' # Error: Multiple matches
#' crop.finder(crop_db, "Category", "Cereal")
#' # Error: Several lines found ('Category' = 'Cereal' -> 1, 2)
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @keywords internal
#'
#' @export
crop.finder <- function(
    data,
    data.cols,
    crop
) {

  row.ids <- lapply(seq_along(data.cols), function(i) {
    which(data[[data.cols[i]]] == crop[i])
  })

  row.result <- base::Reduce(intersect, row.ids)

  # Validating result
  if (length(row.result) == 0) {
    stop(sprintf("No matching lines found ('%s')",
                 paste(paste(data.cols, crop, sep = "' = '"), collapse = "', '")))
  }
  if (length(row.result) > 1) {
    stop(sprintf("Several lines found ('%s' -> rows: %s)",
                 paste(paste(data.cols, crop, sep = "' = '"), collapse = "', '"),
                 paste(row.result, collapse = ", ")))
  }

  return(row.result)
}

