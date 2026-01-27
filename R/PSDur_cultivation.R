#' Phenological Stage Duration during cultivation periods
#'
#' @description
#' Computes the duration of phenological stages (e.g., vegetative, reproductive,
#' maturation) for a crop based on cultivation period dates (t1 to t2) and
#' relative stage duration parameters. Returns a data frame with stage durations
#' for each unique cultivation period combination.
#'
#' @param crop.ID Character string. Unique identifier for the crop cultivation
#'   (e.g., "Maize_2024", "Winter_Wheat_North").
#' @param crop.label Character string. Crop name matching entries in \code{PSRD.dt}
#'   (e.g., "Maize", "Wheat").
#' @param crop.category Character string. Crop category matching entries in
#'   \code{PSRD.dt} (e.g., "Cereal", "Legume").
#' @param year Integer. Year of cultivation (used for duration calculation and
#'   output labeling).
#' @param t1.label Character string. Label for the first date (e.g., "Sowing",
#'   "Planting"). Used to rename the output column. Optional.
#' @param t2.label Character string. Label for the second date (e.g., "Harvest",
#'   "Maturity"). Used to rename the output column. Optional.
#' @param t1.DOY SpatRaster. Day of year (DOY) for the cultivation start date.
#' @param t2.DOY SpatRaster. Day of year (DOY) for the cultivation end date.
#' @param cultivation.dur SpatRaster. Pre-calculated cultivation duration in days. If
#'   provided, duration calculation is skipped. Optional.
#' @param turbo Logical. If \code{TRUE}, uses optimized computation for duration
#'   calculation. Default: \code{TRUE}.
#' @param NAs Character vector. Patterns to exclude as NA values in the format
#'   "t1:t2:duration" (e.g., "NaN:NaN:NA"). Default: \code{c("NaN:NaN:NA")}.
#' @param PSRD.dt Data frame. Reference table containing relative phenological
#'   stage durations from \code{CoveR::PSDur}. Must include columns matching \code{PSRD.crop.label},
#'   \code{PSRD.crop.category}, and columns ending with "_relative_duration".
#' @param PSRD.crop.label Character string. Column name in \code{PSRD.dt}
#'   containing crop labels.
#' @param PSRD.crop.category Character string. Column name in \code{PSRD.dt}
#'   containing crop categories.
#' @param floor.duration Logical. If \code{TRUE}, floor phenological stage
#'   durations to integer days. Default: \code{TRUE}.
#' @param floor.days Logical. If \code{TRUE}, floor cultivation duration to
#'   integer days. Default: \code{TRUE}.
#' @param save.dir Character string. Directory path to save output CSV file.
#'   If missing, file is not saved. Optional.
#' @param note Character string. Additional note to append to output filename.
#'   Optional.
#' @param collapse.name Logical. If \code{TRUE}, removes spaces from output
#'   filename. Default: \code{TRUE}.
#' @param fileEncoding Character string. File encoding for CSV export.
#'   Default: \code{"latin1"}.
#'
#' @return A data frame with the following structure:
#' \describe{
#'   \item{Crop.ID}{Crop identifier}
#'   \item{Category}{Crop category}
#'   \item{Crop}{Crop label}
#'   \item{t1_DOY (or custom label)}{Start DOY for each unique cultivation period}
#'   \item{t2_DOY (or custom label)}{End DOY for each unique cultivation period}
#'   \item{Duration_days}{Total cultivation duration in days}
#'   \item{[Stage]_days}{Duration in days for each phenological stage (one column
#'     per stage found in \code{PSRD.dt})}
#' }
#'
#' @details
#' The function performs the following workflow:
#' \enumerate{
#'   \item Calculates cultivation duration from \code{t1.DOY} and \code{t2.DOY}
#'     using \code{\link{cultivation.duration}} (or uses pre-calculated \code{duration})
#'   \item Extracts all unique combinations of (t1, t2, duration) from input rasters
#'   \item Removes NA patterns and organizes data into a data frame
#'   \item Finds crop-specific relative stage durations in \code{PSRD.dt} using
#'     \code{\link{crop.finder}}
#'   \item Calculates absolute stage durations by multiplying total duration by
#'     relative proportions
#'   \item Optionally floors stage durations to integer days
#'   \item Optionally saves results to CSV
#' }
#'
#' @section Reference Table Structure:
#' \code{PSRD.dt} must contain:
#' \itemize{
#'   \item Columns specified by \code{PSRD.crop.label} and \code{PSRD.crop.category}
#'   \item Columns ending with "_relative_duration" (e.g., "Vegetative_relative_duration")
#'   \item Relative durations must sum to 1.0 for each crop
#' }
#'
#' @examples
#' \dontrun{
#' # Create reference table for phenological stages
#' PSRD_ref <- data.frame(
#'   Crop = c("Maize", "Wheat", "Soybean"),
#'   Category = c("Cereal", "Cereal", "Legume"),
#'   SB_ = c(0.40, 0.50, 0.45),
#'   Reproductive_relative_duration = c(0.35, 0.30, 0.35),
#'   Maturation_relative_duration = c(0.25, 0.20, 0.20)
#' )
#'
#' # Load DOY rasters
#' sowing_DOY <- rast("path/to/215_2024_SB_DOY.tif")
#' harvest_DOY <- rast("path/to/215_2024_H_DOY.tif")
#'
#' # Calculate phenological stage durations
#' maize_stages <- PSDur.cultivation(
#'   crop.ID = "Maize_2024",
#'   crop.label = "Corn",
#'   crop.category = "Cereal",
#'   year = 2024,
#'   t1.label = "SB",
#'   t2.label = "N",
#'   t1.DOY = sB_DOY,
#'   t2.DOY = H_DOY,
#'   PSRD.dt = PSRD_ref, # from CoveR::PSDur
#'   PSRD.crop.label = "Crop",
#'   PSRD.crop.category = "Category",
#'   save.dir = "output/",
#'   note = "irrigated"
#' )
#'
#' # View results
#' head(corn_stages)
#' #   Crop.ID Category  Crop       SB_DOY       H_DOY  Duration_days          SB_days
#' # 1 215  Cereal Corn        120         300            180              72
#' #   P10PrC_days  P50PrC_days  H_days
#' # 1          63           45       1
#'
#' # With pre-calculated duration
#' duration_rast <- rast("path/to/duration.tif")
#'
#' wheat_stages <- PSDur.cultivation(
#'   crop.ID = "Wheat_2024",
#'   crop.label = "Wheat",
#'   crop.category = "Cereal",
#'   year = 2024,
#'   t1.DOY = SB_DOY,
#'   t2.DOY = H_DOY,
#'   PSRD.dt = PSRD_ref, # from CoveR::PSDur
#'   PSRD.crop.label = "Crop",
#'   PSRD.crop.category = "Category"
#' )
#' }
#'
#' @seealso
#' \code{\link{cultivation.duration}} for cultivation duration calculation,
#' \code{\link{PSDur}} for phenological stage duration calculation,
#' \code{\link{crop.finder}} for locating crop parameters
#'
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
PSDur.cultivation <- function(
    crop.ID,
    crop.label,
    crop.category,
    year,
    t1.label,
    t2.label,
    t1.DOY,
    t2.DOY,
    cultivation.dur, # optional
    force.winter = NULL,
    winter.threshold = 180,
    turbo = TRUE,
    NAs = c("NaN:NaN:NA", "NaN:NaN:NaN", "NA:NA:NA", "NaN:NA:NA", "NA:NaN:NA", "NA:NA:NA", "NaN:NA:NaN", "NA:NaN:NaN"),
    PSRD.dt,
    PSRD.crop.label,
    PSRD.crop.category,
    floor.duration = TRUE,
    floor.days = TRUE,
    save.dir,
    note,
    collapse.name = TRUE,
    fileEncoding = "latin1"
    ) {

  # If cultivation.dur is not provided, calculate it from t1.DOY and t2.DOY
  if (missing(cultivation.dur)) {

    # If a save directory is provided, construct output file path for intermediate duration raster
    if (!missing(save.dir)) {
      output.file <- paste("DOY", crop.ID, "duration", year, sep = "_")
      if (!missing(note)) {
        output.file <- paste(output.file, note, sep = "_")
      }
      output.file <- paste0(save.dir, output.file, ".tif")
    }

    # Calculate the duration in days between t1 and t2
    cultivation.dur <- CoveR::cultivation.duration(t1.DOY = t1.DOY, t2.DOY = t2.DOY, t2.year = year, force.winter = force.winter, winter.threshold = winter.threshold, turbo = turbo, floor.days = floor.days, output.file = output.file)
  }

  # Extract and organize cultivation data
  cult.dur.days <- terra::values(cultivation.dur, mat = FALSE) # Duration in days for each pixel
  t1.days <- floor(terra::values(t1.DOY, mat = FALSE)) # Start DOY, floored to integer
  t2.days <- floor(terra::values(t2.DOY, mat = FALSE)) # End DOY, floored to integer

  # Create string combinations: "t1:t2:duration" for each pixel allowing tracking of unique cultivation period combinations across the landscape
  pairs.t1.t2.dur <- paste(t1.days, t2.days, cult.dur.days, sep = ":")

  # Remove unwanted couples
  pairs.t1.t2.dur.uniq <- unique(pairs.t1.t2.dur) # Keep only unique combinations of t1:t2:duration
  pairs.t1.t2.dur.uniq <- pairs.t1.t2.dur.uniq[-which(pairs.t1.t2.dur.uniq %in% NAs)]  # Remove NA patterns
  pairs.t1.t2.dur.uniq <- sort(pairs.t1.t2.dur.uniq) # Sort combinations alphabetically/numerically for consistent output

  # Check if any valid combinations remain after filtering
  if (length(pairs.t1.t2.dur.uniq) == 0) {
    warning("No valid cultivation periods found after removing NAs")
    stop()
  }

  # Split each "t1:t2:duration" string into three components and make a matrix
  parsed.values <- strsplit(pairs.t1.t2.dur.uniq, ":", fixed = TRUE)
  parsed.matrix <- do.call(rbind, parsed.values)

  # Build data frame with crop identification and cultivation period information
  dt.cultiv <- data.frame(
    Crop.ID = crop.ID, # Crop identifier (repeated)
    Category = crop.category, # Crop category (repeated)
    Crop = crop.label, # Crop name (repeated)
    t1_DOY = as.numeric(parsed.matrix[, 1]), # Start DOY
    t2_DOY = as.numeric(parsed.matrix[, 2]), # End DOY
    Duration_days = as.numeric(parsed.matrix[, 3]), # Total duration
    stringsAsFactors = FALSE # Prevent automatic factor conversion
  )

  # Rename column names
  if (!missing(t1.label)) {
    names(dt.cultiv)[4] <- paste0(t1.label, "_DOY")
  }
  if (!missing(t2.label)) {
    names(dt.cultiv)[5] <- paste0(t2.label, "_DOY")
  }


  # Find crop-specific phenological stage parameters
  # Locate the row in PSRD.dt that matches the current crop's category and label
  row.id <- CoveR::crop.finder(data = PSRD.dt,
                               data.cols = c(PSRD.crop.category, PSRD.crop.label),
                               crop = c(crop.category, crop.label))

  # select the corresponding row
  relative.PSRD.cols <- PSRD.dt[row.id, grep("_relative_duration$", colnames(PSRD.dt)), drop = FALSE]


  # Calculate phenological stage durations
  col.names <- names(relative.PSRD.cols)
  new.names <- sub("_relative_duration$", "_days", col.names)

  # For each phenological stage, calculate absolute duration in days
  for (i in seq_along(relative.PSRD.cols)) {
    stage_duration <- dt.cultiv$Duration_days * as.numeric(relative.PSRD.cols[[i]])
    dt.cultiv[[new.names[i]]] <- if (floor.duration) {floor(stage_duration)} else {stage_duration}
  }


  # saving
  if (!missing(save.dir)) {
    # Construct filename
    file.name <-  paste("PhenologicalStageDuration", crop.ID, crop.category, crop.label, year, sep = "_")

    if (!missing(note)) {
      file.name <- paste(file.name, note, sep = "_")
    }
    if (collapse.name) {file.name <- gsub(" ", "", file.name)}

    file.path <- paste0(save.dir, paste0(file.name, ".csv"))

    utils::write.table(dt.cultiv, paste0(save.dir, file.name, ".csv"), sep = ";", row.names = FALSE, fileEncoding = fileEncoding)

    message(sprintf("Results saved to: '%s'", file.path))
  }

  return(dt.cultiv)
}
