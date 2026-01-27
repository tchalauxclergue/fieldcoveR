#' Calculate Phenological Stage Duration
#'
#' @description
#' Computes the duration between consecutive crop phenological stages for multiple
#' crops or observations. Processes a dataset containing stage dates and calculates
#' time intervals between stages, handling missing stages and providing total
#' cultivation duration.
#'
#' @param data A data frame containing crop stage calendar dates. Each row represents
#'   one crop/observation, and columns contain dates for different phenological stages.
#' @param crop.info Optional. A character vector specifying column names from
#'   \code{data} to include as identifying information in the output (e.g.,
#'   crop ID, variety, location). These columns will be prepended to the results.
#' @param stages A character vector of column names from \code{data} representing
#'   the chronological sequence of crop stages.
#' @param stage.total.remove A character vector of column names from \code{data}
#'   representing the chronological sequence of crop stages which should not be
#'   considered when calculating the cultivation duration (eg. operation before
#'   seeding, then remove [F]allow).
#' @param stage.skip A character string indicating the value used in \code{data}
#'   to mark skipped or non-recorded stages. Default is \code{"n.r."} (not recorded).
#'   When a stage is skipped, duration is calculated to the next available stage.
#' @param unit A character string specifying the time units for duration calculation.
#'   Options include \code{"days"} (default and recommended), \code{"weeks"},
#'   \code{"hours"}, etc. See \code{\link[base]{difftime}} for all options.
#' @param inclusive Logical. If \code{TRUE}, both start and end dates are included
#'   in duration counts (adds 1 to each duration). Default is \code{FALSE}.
#' @param year Optional. An integer specifying the year to use when dates are in
#'   short format (without year). If not provided, the current year is used.
#'   Only applicable when dates are in short format. Passed to \code{\link[CoveR]{duration}}.
#' @param forced.format Optional. A character vector indicating the date format to
#'   bypass format research by \code{\link[CoveR]{date.format.finder}}.
#'   Format specifications should follow \code{\link[base]{strptime}} conventions.
#' @param short.format Optional. A character vector of additional short
#'   date formats (without year) to test beyond the default formats.
#'   Format specifications should follow \code{\link[base]{strptime}} conventions.
#'   Passed to \code{\link[CoveR]{duration}} and then to \code{\link[CoveR]{date.format.finder}}.
#' @param long.format Optional. A character vector of additional long
#'   date formats (with year) to test beyond the default formats.
#'   Format specifications should follow \code{\link[base]{strptime}} conventions.
#'   Passed to \code{\link[CoveR]{duration}} and then to \code{\link[CoveR]{date.format.finder}}.
#' @param save.dir Optional. A character string specifying the directory path where
#'   results should be saved as a CSV file. If not provided, results are not saved.
#' @param note Optional. A character string to append to the output filename for
#'   identification purposes. Only used when \code{save.dir} is specified.
#' @param sep Character string specifying the field separator for the output CSV
#'   file. Default is \code{";"}.
#' @param fileEncoding Character string specifying the file encoding for the output
#'   CSV file. Default is \code{"latin1"}.
#'
#' @details
#' \strong{Stage Processing:}
#'
#' The function processes stages sequentially:
#' \itemize{
#'   \item For each row (crop), it calculates durations between consecutive stages
#'   \item When a stage contains \code{stage.skip}, it's skipped and duration is
#'     calculated to the next available stage
#'   \item Skipped stages are marked with \code{stage.skip} in the output
#'   \item The last stage in \code{stages} serves only as an end point (no duration
#'     column is created for it)
#' }
#'
#' \strong{Output Structure:}
#'
#' The returned data frame contains:
#' \itemize{
#'   \item Crop information columns (if \code{crop.info} is specified)
#'   \item One column per stage transition (e.g., "F_days", "SB_days")
#'   \item A total duration column summing all stage durations
#'   \item Rows corresponding to crops/observations from \code{data}
#' }
#'
#' \strong{File Naming Convention:}
#'
#' When \code{save.dir} is provided, the output file is named:
#' \code{CropStageDuration_<unit>[_<note>].csv}
#'
#'
#' \strong{Column Naming:}
#'
#' Duration columns are named after the \strong{starting stage} of each interval.
#' For stages \code{c("F", "SB", "H")}, columns will be \code{"F_days"} (F to SB)
#' and \code{"SB_days"} (SB to H).
#'
#' \strong{Skipped Stages Handling:}
#'
#' When a stage is marked as skipped:
#' \itemize{
#'   \item The duration spans from the previous recorded stage to the next
#'     recorded stage
#'   \item The output shows \code{stage.skip} for the skipped stage column
#'   \item Total duration still accounts for the full period
#' }
#'
#' @return
#' A data frame with the following structure:
#' \itemize{
#'   \item Crop information columns (if specified in \code{crop.info})
#'   \item Duration columns for each stage transition, named as
#'     \code{<stage>_<unit>} (e.g., "F_days", "SB_days")
#'   \item A final column \code{Total_duration_<unit>} containing the sum of
#'     all stage durations for each crop
#'   \item Cells contain numeric durations or \code{stage.skip} value for
#'     skipped stages
#' }
#'
#' @note
#' \itemize{
#'   \item All dates within a row should use the same format
#'   \item Column names in \code{stages} must exactly match column names in \code{data}
#'   \item The \code{stages} vector should be in chronological order
#'   \item \code{NA} values in date columns may cause errors; use \code{stage.skip}
#'     instead for missing observations
#'   \item If \code{save.dir} is provided, ensure the directory exists and is writable
#' }
#'
#' @seealso
#' \code{\link[CoveR]{duration}} for individual duration calculation,
#' \code{\link[CoveR]{date.format.finder}} for date format detection,
#' \code{\link[base]{difftime}} for time difference calculation
#'
#' @examples
#' # Create sample data
#' crop_data <- data.frame(
#'   CropID = c("C001", "C002", "C003"),
#'   Variety = c("Var1", "Var2", "Var1"),
#'   F = c("01-Mar", "05-Mar", "10-Mar"),
#'   SB = c("15-May", "20-May", "18-May"),
#'   P50PrC = c("01-Jul", "n.r.", "05-Jul"),
#'   H = c("15-Jul", "20-Jul", "18-Jul")
#' )
#'
#' # Basic usage
#' PSDur(
#'   data = crop_data,
#'   crop.info = c("CropID", "Variety"),
#'   stages = c("F", "SB", "P50PrC", "H")
#' )
#'
#' # Result structure:
#' # CropID | Variety | F_days | SB_days | P50PrC_days | Total_duration_days
#' # C001   | Var1    | 75     | 47      | 14          | 136
#' # C002   | Var2    | 76     | n.r.    | n.r.        | 137 (Fallow to Harvest)
#' # C003   | Var1    | 69     | 48      | 13          | 130
#'
#' # With inclusive counting
#' PSDur(
#'   data = crop_data,
#'   stages = c("F", "SB", "P50PrC", "H"),
#'   inclusive = TRUE
#' )
#'
#' # Different time units
#' PSDur(
#'   data = crop_data,
#'   stages = c("F", "SB", "P50PrC", "H"),
#'   unit = "weeks"
#' )
#'
#' # With short unclear date format and year specification
#' data.frame(
#'   ID = c("A", "B"),
#'   Stage1 = c("01/03", "05/03"),
#'   Stage2 = c("15/05", "20/05"),
#'   Stage3 = c("01/07", "15/07")
#' )
#'
#' PSDur(
#'   data = crop_data_short,
#'   crop.info = "ID",
#'   stages = c("Stage1", "Stage2", "Stage3"),
#'   forced.format = "%d/%m",
#'   year = 2024
#' )
#'
#' \dontrun{
#' # Save results to file
#' PSDur(
#'   data = crop_data,
#'   crop.info = c("CropID", "Variety"),
#'   stages = c("F", "SB", "P50PrC", "H"),
#'   save.dir = "./results/",
#'   note = "test"
#' )
#' # Creates: ./results/CropStageDuration_days_2025_test.csv
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
PSDur <- function(
    data,
    crop.info,
    stages,
    stage.total.remove,
    stage.skip = "n.r.",
    unit = "days",
    inclusive = FALSE,
    year,
    forced.format,
    date.short.format,
    date.long.format,
    save.dir,
    note,
    sep = ";",
    fileEncoding = "latin1"
) {

  # Input validation
  if (!is.data.frame(data)) {
    stop("'data' must be a data frame")
  }

  if (length(stages) < 2) {
    stop("'stages' must contain at least 2 stage names")
  }

  if (missing(year)) {
    year <- as.integer(format(Sys.Date(), "%Y"))
    message(sprintf("Using current year (i.e, %s)", year))
  }

  ## Check that all stages exist in data
  missing_stages <- stages[!stages %in% colnames(data)]
  if (length(missing_stages) > 0) {
    stop(sprintf(
      "The following stages are not found in data columns: %s",
      paste(missing_stages, collapse = ", ")
    ))
  }

  ## Check crop.info columns exist
  if (!missing(crop.info)) {
    missing_info <- crop.info[!crop.info %in% colnames(data)]
    if (length(missing_info) > 0) {
      stop(sprintf(
        "The following crop.info columns are not found in data: %s",
        paste(missing_info, collapse = ", ")
      ))
    }
  }


  # Create column names for duration data
  duration_cols <- paste(stages, unit, sep = "_")

  # Initialize results data frame
  PSDur.df <- data.frame(matrix(NA, nrow = nrow(data), ncol = length(duration_cols)))
  colnames(PSDur.df) <- duration_cols

  # Track skipped stage coordinates
  skip.coord <- list()


  # Calculate durations for each crop
  for (c in 1:nrow(data)) {
    j <- 1

    while (j < length(stages)) {
      disc <- 1  # Distance to next available stage

      # Find next non-skipped stage
      while ((j + disc) <= length(stages) &&  data[c, stages[j + disc]] == stage.skip) {
        skip.coord[[length(skip.coord) + 1]] <- c(c, j + disc)
        disc <- disc + 1
      }

      # Check if we've reached the end
      if ((j + disc) > length(stages)) {
        break
      }

      # Get dates
      date.start <- as.character(data[c, stages[j]])
      date.end <- as.character(data[c, stages[j + disc]])

      # Skip if start date is also marked as skipped
      if (date.start != stage.skip && date.end != stage.skip) {
        # Calculate duration with error handling
        tryCatch({
          PSDur.df[c, j] <- CoveR::duration(
            date.start = date.start,
            date.end = date.end,
            year.end = year,
            forced.format = forced.format,
            short.format = date.short.format,
            long.format = date.long.format,
            inclusive = inclusive,
            units = unit
          )
        }, error = function(e) {
          warning(sprintf(
            "Error calculating duration for row %d, stage '%s' to '%s': %s",
            c, stages[j], stages[j + disc], e$message
          ))
          PSDur.df[c, j] <- NA
        })
      }

      # Move to next stage
      j <- j + 1
    }
  }

  # Assign 0 value to the last stage
  PSDur.df[[duration_cols[length(duration_cols)]]] <- 0

  # Calculate total duration
  if (!missing(stage.total.remove)) {
    stg <- stages[-which(stage.total.remove %in% stages)] # allow to remove some stages
  } else {
    stg <- stages
  }
  sum.cols <- paste(stg[-length(stg)], unit, sep = "_")

  PSDur.df[[paste("Total_duration", stg[1], stg[length(stg)], unit, sep = "_")]] <- rowSums(PSDur.df[sum.cols], na.rm = TRUE)


  # Mark skipped stages
  if (length(skip.coord) > 0) {
    skip.matrix <- do.call(rbind, skip.coord)
    for (i in 1:nrow(skip.matrix)) {
      PSDur.df[skip.matrix[i, 1], skip.matrix[i, 2]] <- stage.skip
    }
  }

  # Add crop information
  if (!missing(crop.info)) {
    PSDur.df <- cbind(data[, crop.info, drop = FALSE], PSDur.df)
  }

  # saving
  if (!missing(save.dir)) {
    # Construct filename
    file.name <- paste("PhenologicalStageDuration", unit, year, sep = "_")
    if (!is.null(note)) {
      file.name <- paste(file.name, note, sep = "_")
    }
    file.path <- file.path(save.dir, paste0(file.name, ".csv"))

    utils::write.table(PSDur.df, paste0(save.dir, file.name, ".csv"), sep = ";", row.names = FALSE, fileEncoding = fileEncoding)
  }

  return(PSDur.df)
}


