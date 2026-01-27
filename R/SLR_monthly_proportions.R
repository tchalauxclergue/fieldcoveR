#' Calculate Monthly Proportions of Soil Loss Ratio (SLR) by Phenological Stage
#'
#' This function combines phenological stage monthly proportions with Soil Loss Ratio
#' values to calculate the monthly distribution of erosion risk for each crop.
#'
#' @param PSmp Data frame containing phenological stage monthly proportions.
#'   Must include columns for crop identification, phenological stages, and
#'   monthly proportions (e.g., "Jan_2010", "Feb_2010", etc.)
#' @param SLR Data frame containing Soil Loss Ratio values for each crop and
#'   phenological stage. Must include columns specified in `SLR.cols` and
#'   stage columns matching `stages` parameter.
#' @param year Integer. Reference year for the cultivation period.
#' @param SLR.cols Character vector of column names in `SLR` for crop identification.
#'   Default: `c("Crop", "cultiv.period_type", "Previous_crop")`.
#' @param SLR.spec Character vector specifying the crop characteristics to filter
#'   in `SLR` data. Must match order of `SLR.cols`.
#'   Default: `c("Small grain", "conventional", "")`
#' @param stages Character vector of phenological stage codes in chronological order.
#'   Default: `c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H")`
#' @param PSmp.cols Character vector of length 2: `c(column_name, value)`.
#'   Used to filter `PSmp` data (e.g., `c("Category", "Fall cereals")`).
#'   Default: `c("Category", "Fall cereals")`
#' @param PSmp.pheno.stage Character. Name of the column in `PSmp` containing
#'   phenological stage codes. Default: `"Phenological.stage"`
#' @param cultiv.period Character vector of monthly column names in chronological order
#'   (e.g., `c("Jan_2010", "Feb_2010", ...)`)
#' @param col.crop.id Character. Column name for crop identifier. Default: `"Crop.ID"`
#' @param col.crop.category Character. Column name for crop category. Default: `"Category"`
#' @param col.crop.label Character. Column name for crop label. Default: `"Crop"`
#' @param t1.stage.DOY Character. Column name for start stage DOY. Default: `"SB_DOY"`
#' @param t2.stage.DOY Character. Column name for end stage DOY. Default: `"H_DOY"`
#' @param cultiv.duration Character. Column name for cultiv.period duration. Default: `"Duration_days"`
#' @param t1.t2.group Character. Column name for grouping variable. Default: `"t1.t2.group"`
#' @param Phenological.order Character. Column name for phenological order. Default: `"Phenological.order"`
#' @param Phenological.stage Character. Column name for phenological stage. Default: `"Phenological.stage"`
#' @param PS.Duration Character. Column name for phenological stage duration. Default: `"PS.Duration"`
#' @param digits Integer. Number of decimal places for rounding. Default: `3`
#' @param save.dir Character string. Directory path to save output CSV file.
#'   If missing, file is not saved. Optional.
#' @param note Character string. Additional note to append to output filename.
#'   Optional.
#' @param fileEncoding Character string. File encoding for CSV export.
#'   Default: \code{"latin1"}.
#'
#' @return A named list with two elements:
#'   \describe{
#'     \item{SLR.couple}{Data frame with SLR values multiplied by monthly proportions
#'       for each phenological stage. Rows ordered by phenological order and grouping variable}
#'     \item{SLR.stage}{Data frame with cumulative monthly SLR values grouped by `t1.t2.group`.
#'       Contains summed values across all phenological stages for each group}
#'   }
#'
#' @details
#' The function performs the following steps:
#' \enumerate{
#'   \item For each phenological stage in `stages`:
#'     \itemize{
#'       \item Filters `PSmp` rows matching the stage
#'       \item Filters `SLR` rows matching `SLR.spec` criteria
#'       \item Multiplies monthly proportions by corresponding SLR value
#'     }
#'   \item Combines all stages into a single data frame
#'   \item Sorts by phenological order and grouping variable
#'   \item Calculates cumulative monthly SLR per group
#' }
#'
#' @examples
#' \dontrun{
#' # Basic usage with default parameters
#' result <- SLR.mp(
#'   PSmp = PSmp.2001.202,
#'   SLR = crops.SLR,
#'   cultiv.period = c("Jan_2010", "Feb_2010", "Mar_2010", "Apr_2010",
#'                   "May_2010", "Jun_2010", "Jul_2010", "Aug_2010",
#'                   "Sep_2010", "Oct_2010", "Nov_2010", "Dec_2010")
#' )
#'
#' # Access detailed results
#' slr_by_stage <- result$SLR.couple
#' slr_cumulative <- result$SLR.stage
#'
#' # Custom crop specification
#' result_custom <- SLR.mp(
#'   PSmp = my_phenology_data,
#'   SLR = my_slr_data,
#'   SLR.spec = c("Wheat", "organic", "legume"),
#'   stages = c("Emergence", "Tillering", "Heading", "Ripening", "Harvest"),
#'   cultiv.period = month_cols,
#'   digits = 4
#' )
#' }
#'
#' @seealso
#' \code{\link[CoveR]{crop.finder}} for crop filtering functionality
#'
#' @export
SLR.monthly.proportions <- function(
    PSmp,
    SLR,
    year,
    SLR.cols = c("Crop", "Cultivation_type", "Previous_crop"),
    SLR.spec,
    PSmp.cols,
    PSmp.pheno.stage = "Phenological.stage",
    stages = c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H"),
    cultiv.period,
    col.crop.id = "Crop.ID",
    col.crop.category = "Category",
    col.crop.label = "Crop",
    t1.stage.DOY = "SB_DOY",
    t2.stage.DOY = "H_DOY",
    cultiv.duration = "Duration_days",
    t1.t2.group = "t1.t2.group",
    Phenological.order = "Phenological.order",
    Phenological.stage = "Phenological.stage",
    PS.Duration = "PS.Duration",
    digits = 3,
    save.dir,
    note,
    fileEncoding = "latin1"
) {

  require(dplyr)

  # ----- INPUT VALIDATION -----

  # Validate PSmp
  required.PSmp.cols <- c(col.crop.id, col.crop.category, col.crop.label, t1.stage.DOY, t2.stage.DOY, cultiv.duration, t1.t2.group, Phenological.order, PSmp.pheno.stage, PS.Duration, cultiv.period)

  missing.PSmp <- setdiff(required.PSmp.cols, names(PSmp))
  if (length(missing.PSmp) > 0) {
    stop("Missing columns in PSmp: ", paste(missing.PSmp, collapse = ", "))
  }

  # Validate SLR
  required.SLR.cols <- c(SLR.cols, stages)
  missing.SLR <- setdiff(required.SLR.cols, names(SLR))
  if (length(missing.SLR) > 0) {
    stop("Missing columns in SLR: ", paste(missing.SLR, collapse = ", "))
  }

  # Validate stages exist in PSmp
  PSmp.stages <- unique(PSmp[[PSmp.pheno.stage]])
  missing.stages <- setdiff(stages, PSmp.stages)
  if (length(missing.stages) > 0) {
    warning("Stages not found in PSmp data: ", paste(missing.stages, collapse = ", "))
  }

  # Validate SLR.spec length matches SLR.cols
  if (length(SLR.spec) != length(SLR.cols)) {
    stop("'SLR.spec' length (", length(SLR.spec),
         ") must match 'SLR.cols' length (", length(SLR.cols), ")")
  }

  # Validate cultiv.period columns
  if (length(cultiv.period) == 0) {
    stop("'cultiv.period' must contain at least one month column name")
  }

  # Validate digits
  if (!is.numeric(digits) || digits < 0) {
    stop("'digits' must be a non-negative integer")
  }


  # ----- MAIN -----

  # Define columns to keep in output
  cols.PSmp <- c(col.crop.id, col.crop.category, col.crop.label, t1.stage.DOY, t2.stage.DOY, cultiv.duration, t1.t2.group, Phenological.order, Phenological.stage, PS.Duration)

  # Initialize result list
  result.list <- list()

  # Loop through each phenological stage
  for (s in stages) {

    # Filter rows for current phenological stage
    PSmp.i <- which(PSmp[[PSmp.pheno.stage]] == s)

    # Skip if no rows found for this stage
    if (length(PSmp.i) == 0) {
      warning("No data found for phenological stage: ", s)
      next
    }

    # Select SLR for the specific crop characteristics
    SLR.i <- CoveR::crop.finder(SLR, data.cols = SLR.cols, crop = SLR.spec)

    # Check if SLR crop was found
    if (length(SLR.i) == 0) {
      stop("No matching crop found in SLR data with specifications: ",
           paste(SLR.spec, collapse = ", "))
    }

    if (length(SLR.i) > 1) {
      warning("Multiple crops found in SLR data. Using first match.")
      SLR.i <- SLR.i[1]
    }

    # Get stage index in stages vector
    st <- which(stages == s)

    # Extract SLR value for current stage
    SLR.value <- SLR[SLR.i, stages[st]]

    # Multiply monthly proportions by SLR value
    tempo <- PSmp[PSmp.i, cultiv.period, drop = FALSE] * SLR.value

    # Combine metadata columns with calculated values
    result.row <- data.frame(
      PSmp[PSmp.i, cols.PSmp, drop = FALSE],
      tempo,
      stringsAsFactors = FALSE
    )

    # Store in result list
    result.list[[s]] <- result.row
  }

  # Check if any results were generated
  if (length(result.list) == 0) {
    stop("No results generated. Check input data and stage matching.")
  }

  # Combine all stages into single dataframe
  SLRmp.df <- do.call(rbind, result.list)


  # ----- SORTING AND GROUPING -----

  # Sort by phenological order and grouping variable
  SLRmp.df <- SLRmp.df %>%
    dplyr::arrange(.data[[Phenological.order]]) %>%
    dplyr::arrange(.data[[t1.t2.group]])

  # Reset row names
  rownames(SLRmp.df) <- NULL

  # Calculate cumulative monthly SLR per group
  SLRmp.cumul <- SLRmp.df %>%
    dplyr::group_by(.data[[t1.t2.group]]) %>%
    dplyr::summarise(
      dplyr::across( dplyr::all_of(c(col.crop.id, col.crop.category, col.crop.label, t1.stage.DOY, t2.stage.DOY, cultiv.duration)), dplyr::first ),
      dplyr::across( dplyr::all_of(cultiv.period), ~ base::round(base::sum(.x, na.rm = TRUE), digits = digits) ),
      .groups = "drop"
    )

  # ----- SAVE RESULTS -----
  if (!missing(save.dir)) {
    # Construct filename
    id <- SLRmp.df[[col.crop.id]][1]
    file.name1 <- paste("SLRMonthlyProportion", id, year, sep = "_")
    file.name2 <- paste("SLRStageMonthlyProportion", id, year, sep = "_")

    if (!is.null(note)) {
      file.name1 <- paste(file.name1, note, sep = "_")
      file.name2 <- paste(file.name2, note, sep = "_")
    }

    file.path1 <- file.path(save.dir, paste0(file.name1, ".csv"))
    file.path2 <- file.path(save.dir, paste0(file.name2, ".csv"))

    utils::write.table(SLRmp.df, file.path1, sep = ";", row.names = FALSE, fileEncoding = fileEncoding)
    utils::write.table(SLRmp.cumul, file.path2, sep = ";", row.names = FALSE, fileEncoding = fileEncoding)

  }


  # ----- RETURN RESULTS -----

  to.return <- list(SLRmp.df, SLRmp.cumul)
  names(to.return) <- c("SLR.Pstages", "SLR.cumul" )

  return(to.return)
}
