#' Calculate Phenological Stage Relative Duration
#'
#' @description
#' Computes the relative duration of each crop phenological stage as a proportion
#' of the total cultivation period. Transforms absolute stage durations into
#' normalized values between 0 and 1.
#'
#' @param data A data frame containing crop stage durations and total duration.
#'   Typically the output from \code{\link[CoveR]{PSDur}} or similar function.
#'   Each row represents one crop/observation.
#' @param crop.info Optional. A character vector specifying column names from
#'   \code{data} to include as identifying information in the output (e.g.,
#'   crop ID, variety, location). These columns will be prepended to the results.
#' @param stages A character vector of column names from \code{data} containing
#'   the absolute stage durations to be converted to relative durations.
#'   Should match column names from \code{\link[CoveR]{PSDur}} output.
#' @param total.duration A character string specifying the column name in \code{data}
#'   that contains the total cultivation duration. Used as denominator for
#'   calculating relative durations (e.g., "Total_duration_SB_H_days").
#' @param stage.skip A character string indicating the value used in \code{data}
#'   to mark skipped or non-recorded stages. Default is \code{"n.r."} (not recorded).
#'   Skipped stages are preserved in the output with the same marker.
#' @param digits Integer specifying the number of decimal places for rounding
#'   relative duration values. Default is \code{2}.
#' @param unit Optional. A character string specifying the time unit label of phenological
#' stage duration to remove from column names (e.g., typically "days"). If provided, the unit
#'   is stripped from stage names in output columns.
#' @param unit.sep Character string specifying the separator between stage names
#'   and unit in input column names. Default is \code{"_"}. Used when \code{unit}
#'   is specified to clean column names.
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
#' \strong{Calculation Method:}
#'
#' For each crop and each stage, the relative duration is calculated as:
#' \deqn{Stage Relative Duration = \frac{Stage Duration}{Total Duration}}
#'
#' Values range from 0 to 1, where:
#' \itemize{
#'   \item 0.00 indicates the stage had negligible duration
#'   \item 1.00 would indicate the stage occupied the entire cultivation period
#'   \item Sum of all relative durations for a crop equals 1.00 (accounting for rounding)
#' }
#'
#' \strong{Typical Workflow:}
#'
#' This function is typically used after \code{\link[CoveR]{PSDur}}:
#' \enumerate{
#'   \item \code{\link[CoveR]{PSDur}} calculates absolute stage durations
#'   \item \code{PSRD} transforms these to relative proportions
#'   \item Results enable cross-crop comparison regardless of total duration
#' }
#'
#' \strong{Column Name Processing:}
#'
#' When \code{unit} is specified, input column names like "F_days" are transformed
#' to output names like "F_relative_duration" by removing the unit suffix.
#'
#' \strong{Skipped Stages:}
#'
#' Stages marked with \code{stage.skip} in the input are:
#' \itemize{
#'   \item Excluded from relative duration calculations
#'   \item Preserved in the output with the same \code{stage.skip} marker
#'   \item Not counted toward the sum of relative durations
#' }
#'
#' @return
#' A data frame containing:
#' \itemize{
#'   \item Crop information columns (if \code{crop.info} is specified)
#'   \item The total duration column from input data
#'   \item Relative duration columns for each stage, named as
#'     \code{<stage>_relative_duration}
#'   \item Numeric values between 0 and 1 (rounded to \code{digits} decimal places)
#'   \item \code{stage.skip} markers for skipped stages
#' }
#'
#' @note
#' \strong{Important Considerations:}
#' \itemize{
#'   \item Input data should come from \code{\link[CoveR]{PSDur}} or have
#'     compatible structure
#'   \item Column names in \code{stages} must exactly match columns in \code{data}
#'   \item The \code{total.duration} column must contain numeric values
#'   \item Zero or \code{NA} values in \code{total.duration} will cause division errors
#'   \item Relative durations may not sum exactly to 1.00 due to rounding
#' }
#'
#' \strong{File Naming Convention:}
#'
#' Output files are named: \code{CropStageRelativeDuration_<year>[_<note>].csv}
#'
#' @seealso
#' \code{\link[CoveR]{PSDur}} for calculating absolute stage durations,
#' \code{\link[base]{round}} for rounding behavior
#'
#' @examples
#' # Assuming you have output from PSDur
#' crop_durations <- data.frame(
#'   CropID = c("C001", "C002", "C003"),
#'   Variety = c("Var1", "Var2", "Var1"),
#'   F_days = c(75, 76, 69),
#'   SB_days = c(47, 61, 48),
#'   P50PrC_days = c(14, "n.r.", 13),
#'   Total_duration_days = c(136, 137, 130)
#' )
#'
#' # Calculate relative durations
#' result <- PSRD(
#'   data = crop_durations,
#'   crop.info = c("CropID", "Variety"),
#'   stages = c("F_days", "SB_days", "P50PrC_days"),
#'   total.duration = "Total_duration_days",
#'   unit = "days"
#' )
#'
#' # Result structure:
#' # CropID | Variety | Total_duration_days | F_relative_duration | SB_relative_duration | P50PrC_relative_duration
#' # C001   | Var1    | 136                 | 0.55                | 0.35                 | 0.10
#' # C002   | Var2    | 137                 | 0.55                | 0.45                 | n.r.
#' # C003   | Var1    | 130                 | 0.53                | 0.37                 | 0.10
#'
#' # With different rounding
#' result_precise <- PSRD(
#'   data = crop_durations,
#'   stages = c("F_days", "SB_days", "P50PrC_days"),
#'   total.duration = "Total_duration_days",
#'   digits = 4
#' )
#'
#' # Directly from PSDur output
#' \dontrun{
#' # Step 1: Calculate absolute durations
#' absolute <- PSDur(
#'   data = my_crop_data,
#'   crop.info = "CropID",
#'   stages = c("F", "SB", "P50PrC", "H")
#' )
#'
#' # Step 2: Calculate relative durations
#' relative <- PSRD(
#'   data = absolute,
#'   crop.info = "CropID",
#'   stages = c("F_days", "SB_days", "P50PrC_days"),
#'   total.duration = "Total_duration_SB_H_days",
#'   unit = "days",
#'   save.dir = "./results/",
#'   note = "analysis"
#' )
#' # Creates: ./results/CropStageRelativeDuration_2024_analysis.csv
#' }
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
PSRD <- function(data, crop.info, stages, total.duration, stage.skip = "n.r.", digits = 2, year, unit, unit.sep = "_", save.dir, note, sep = ";", fileEncoding = "latin1") {

  # ---------- Validate data ----------

  if (!is.data.frame(data)) {
    stop("'data' must be a data frame")
  }

  if (nrow(data) == 0) {
    stop("'data' must contain at least one row")
  }

  # Validate required columns exist
  if (!all(stages %in% colnames(data))) {
    missing_cols <- stages[!stages %in% colnames(data)]
    stop(sprintf(
      "Stage column(s) not found in data: %s",
      paste(missing_cols, collapse = ", ")
    ))
  }

  if (!total.duration %in% colnames(data)) {
    stop(sprintf(
      "Total duration column '%s' not found in data",
      total.duration
    ))
  }

  if (!missing(crop.info) && !all(crop.info %in% colnames(data))) {
    missing_cols <- crop.info[!crop.info %in% colnames(data)]
    stop(sprintf(
      "Crop info column(s) not found in data: %s",
      paste(missing_cols, collapse = ", ")
    ))
  }

  # Validate numeric parameters
  if (!is.numeric(digits) || digits < 0 || digits != floor(digits)) {
    stop("'digits' must be a non-negative integer")
  }

  # Set year with message
  if (missing(year)) {
    year <- as.integer(format(Sys.Date(), "%Y"))
    message(sprintf("Using current year: %s", year))
  }


  # ---------- Initialize results ----------

  # Create output column names
  if (!missing(unit)) {
    # Remove unit suffix from stage names
    stage_names <- gsub(
      pattern = paste0(unit.sep, unit, "$"),
      replacement = "",
      x = stages
    )
  } else {
    stage_names <- stages
  }

  relative_dur_cols <- paste(stage_names, "relative_duration", sep = "_")

  # Result dataframe
  PSRD.df <- data.frame(matrix(NA, nrow = nrow(data), ncol = length(stages)))
  colnames(PSRD.df) <- relative_dur_cols

  # Track skipped stage coordinates
  skip.coord <- list()


  # ---------- Relative duration calculation ----------

  for (c in 1:nrow(data)) {

    # Get total crop duration
    total.val <- data[c, total.duration]

    # Validate total duration
    if (is.na(total.val) || !is.numeric(total.val)) {
      warning(sprintf(
        "Row %s: Total duration is NA or non-numeric, skipping (i.e. %s)",
        c, total.val
      ))
      next
    }

    if (total.val == 0) {
      warning(sprintf(
        "Row %s: Total duration is zero, cannot calculate relative durations",
        c
      ))
      next
    }


    # Process each stage
    for (j in seq_along(stages)) {

      stage.val <- data[c, stages[j]]

      # Check for skip marker
      if (stage.val == stage.skip) {
        skip.coord[[length(skip.coord) + 1]] <- c(c, j)
        next
      }

      # Convert to numeric and validate
      stage.val.num <- suppressWarnings(as.numeric(stage.val))

      if (is.na(stage.val.num)) {
        warning(sprintf(
          "Row %d, stage '%s': Non-numeric value '%s', treating as NA",
          c, stages[j], stage.val
        ))
        next
      }

      # Calculate relative duration
      PSRD.df[c, j] <- round(stage.val.num / as.numeric(total.val), digits = digits)
    }
  }

  # ---------- Mark Skipped Stages ----------

  # Mark skipped stages
  if (length(skip.coord) > 0) {
    skip.matrix <- do.call(rbind, skip.coord)
    for (i in 1:nrow(skip.matrix)) {
      PSRD.df[skip.matrix[i, 1], skip.matrix[i, 2]] <- stage.skip
    }
  }


  # ---------- Assemble outputs ----------

  # Add total duration column
  PSRD.df <- cbind(
    data[, total.duration, drop = FALSE],
    PSRD.df
  )

  # Add crop information
  if (!missing(crop.info)) {
    PSRD.df <- cbind(
      data[, crop.info, drop = FALSE],
      PSRD.df
    )
  }


  # saving
  if (!missing(save.dir)) {
    # Construct filename
    file.name <- paste("PhenologicalStageRelativeDuration", year, sep = "_")
    if (!is.null(note)) {
      file.name <- paste(file.name, note, sep = "_")
    }
    file.path <- file.path(save.dir, paste0(file.name, ".csv"))

    utils::write.table(PSRD.df, paste0(save.dir, file.name, ".csv"), sep = ";", row.names = FALSE, fileEncoding = fileEncoding)
  }

  return(PSRD.df)
}

