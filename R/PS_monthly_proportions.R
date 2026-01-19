#' Phenological Stage monthly proportions calculation
#'
#' @description
#' Computes the proportion of each month occupied by crop phenological stages
#' across the cultivation period. Handles multi-year cultivation periods (e.g.,
#' winter crops) by tracking stages that span from one year to the next.
#'
#' @param data Data frame. Contains crop cultivation data with stage durations,
#'   start/end dates (DOY), and crop identification.
#' @param year Integer. Reference year for the cultivation period.
#' @param stage.cols Character vector. Column names containing phenological stage
#'   durations (e.g., \code{c("F_days", "SB_days", "H_days")}).
#' @param col.crop.id Character string. Column name for crop identifier.
#'   Default: \code{"Crop.ID"}.
#' @param col.crop.category Character string. Column name for crop category.
#'   Default: \code{"Category"}.
#' @param col.crop.label Character string. Column name for crop name.
#'   Default: \code{"Crop"}.
#' @param initial.stage Character string. Abbreviation of the initial phenological
#'   stage (e.g., \code{"SB"} for seedbed). Used as reference point for temporal
#'   calculations. Default: \code{"SB"}.
#' @param t1.stage.DOY Character string. Column name containing the DOY of the
#'   initial stage. Default: \code{"SB_DOY"}.
#' @param t2.stage.DOY Character string. Column name containing the DOY of the
#'   final stage. Default: \code{"H_DOY"}.
#' @param cultiv.duration Character string. Column name containing total
#'   cultivation duration in days. Default: \code{"Duration_days"}.
#' @param unit Character string. Unit label for duration columns (used to clean
#'   stage names). Default: \code{"days"}.
#' @param digits Integer. Number of decimal places for monthly proportion values.
#'   Default: \code{3}.
#'
#' @return
#' Data frame with one row per phenological stage per cultivation period,
#' containing:
#' \itemize{
#'   \item Original crop identification columns
#'   \item \code{Phenological.order}: Numeric stage sequence (1, 2, 3, ...)
#'   \item \code{Phenological.stage}: Stage name without unit suffix
#'   \item \code{PS.Duration}: Stage duration in days
#'   \item Monthly proportion columns: \code{Jan_YYYY}, \code{Feb_YYYY}, etc.
#'     Values represent the fraction of each month occupied by the stage (0-1)
#' }
#'
#' @details
#' The function performs temporal calculations accounting for:
#' \itemize{
#'   \item Stages occurring before the initial stage (e.g., autumn stages for
#'     spring-sown crops)
#'   \item Multi-year cultivation periods (winter crops spanning two calendar years)
#'   \item Variable month lengths (28-31 days) for accurate proportion calculations
#' }
#'
#' Monthly proportions are calculated as:
#' \code{days_in_month_occupied / total_days_in_month}
#'
#' @examples
#' \dontrun{
#' # Example cultivation data
#' cultivation_data <- data.frame(
#'   Crop.ID = 202,
#'   Category = "Winter cereal",
#'   Crop = "Wheat",
#'   SB_DOY = 280,  # October sowing
#'   H_DOY = 200,   # July harvest (next year)
#'   Duration_days = 285,
#'   F_days = 30,
#'   SB_days = 45,
#'   P10PrC_days = 120,
#'   P50PrC_days = 60,
#'   H_days = 30
#' )
#'
#' # Calculate monthly proportions
#' monthly_props <- PS.monthly.proportions(
#'   data = cultivation_data,
#'   year = 2024,
#'   stage.cols = c("F_days", "SB_days", "P10PrC_days",
#'                  "P50PrC_days", "H_days"),
#'   initial.stage = "SB"
#' )
#'
#' # Result shows proportion of each month occupied by each stage
#' # Example output row:
#' # Crop.ID: 205, Crop = "Wheat", Phenological.stage: "P10PrC",
#' # Nov_2023: 0.667, Dec_2023: 1.000, Jan_2024: 1.000, Feb_2024: 0.517, ...
#' }
#'
#' @seealso
#' \code{\link{days.in.months}} for month length calculation,
#' \code{\link{PSDur.cultivation}} for stage duration calculation
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
PS.monthly.proportions <- function(data, year, stage.cols, col.crop.id = "Crop.ID", col.crop.category = "Category", col.crop.label = "Crop", initial.stage = "SB", t1.stage.DOY = "SB_DOY", t2.stage.DOY = "H_DOY", cultiv.duration = "Duration_days", unit = "days", digits = 3, save.dir, note, fileEncoding = "latin1") {

  # Input validation
  required.cols <- c(col.crop.id, col.crop.category, col.crop.label, t1.stage.DOY, t2.stage.DOY, cultiv.duration, stage.cols)
  missing.cols <- required.cols[!required.cols %in% names(data)]

  # Input validation
  if (length(missing.cols) > 0) {
    stop("Missing column(s) in data: ", paste(missing.cols, collapse = ", "))
  }

  # Number of days in the year before and current year
  days.prev <- CoveR::days.in.months(year - 1)
  days.curr <- CoveR::days.in.months(year)

  days.months <- setNames(
    c(days.prev, days.curr),
    c(paste0(names(days.prev), "_", year - 1),
      paste0(names(days.curr), "_", year))
  )

  # Set number of days per year
  days.in.year <- as.integer(format(as.Date(paste0(year, "-12-31")), "%j"))
  days.in.prev.year <- as.integer(format(as.Date(paste0(year - 1, "-12-31")), "%j"))

  # Initialise result data.frame and preallocate memory space
  n.stages <- length(stage.cols)
  total.rows <- nrow(data) * n.stages

  result.list <- vector("list", total.rows)
  row.counter <- 0
  group.conter <- 1
  asked <- FALSE
  reply2 <- FALSE

  # For each row (i.e. initial stage DOY and cultivation duration)
  for (i in 1:nrow(data)) {

    # Extract stage columns
    dur.cols <- data[i, stage.cols]

    # Identify the index of the starting stage
    initial.stage.j <- grep(initial.stage, names(dur.cols))

    if (length(initial.stage.j) == 0) {
      warning(sprintf("The '%s' phenological stage was not found (row %s). Skipped", initial.stage, i))
      next
    }

    if (length(initial.stage.j) > 1) {
      warning(sprintf("Several '%s' phenological stage founds (row %s). First used", initial.stage, i))
      initial.stage.j <- initial.stage.j[1]
    }

    # Setting values
    ts <- data[[t1.stage.DOY]][i] # time initial stage
    total.duration <- data[[cultiv.duration]][i]  # cultivation duration

    # Find if the cultivation was over more than one year after initial stage
    dur <- ts + total.duration # total cultivation duration
    long <- (dur > days.in.year) # TRUE if longer than the year - keep stage in the previous year

    # For each phenological stage
    for (j in seq_along(dur.cols)) {

      # Phenological stage label
      stage <- names(dur.cols)[j]
      previous.year <- 0 # spring crop memory

      # === t0 calculation ===
      if (j < initial.stage.j) {
        # Stage BEFORE the initial stage (eg.: F before SB)
        duration.to.initial <- sum(unlist(dur.cols[j:(initial.stage.j - 1)])) # (sum(all stage to initial stage) - initial stage duration)
        t0 <- ts - duration.to.initial

        # if t0 is negative - appens when initial stage is the next year compared to the stage (eg. sping crop with F in autumn)
        if (t0 < 0) {
          previous.year <- 1 # keep memory of the move to the previous year
          t0 <- days.in.prev.year + t0 # remove the negative days to the
        }

      } else if (j == initial.stage.j) {
        # Initial pheological stage
        t0 <- ts

      } else {
        # all phenological stage after the initial stage
        t0 <- t1
      }

      # === t1 calculation ===
      t1 <- t0 + dur.cols[[j]] # add the duration of the stage

      if (t1 > days.in.year) { # when reaching the next year
        t1 <- t1 - days.in.year
        if (long) { # for autumn crop
          long <- FALSE # move to the current year
          previous.year <- 1 # keep t0 the previous year
        }
      }

      # Conversion to calendar dates
      origin.t0 <- as.Date(paste0(year - previous.year - long, "-01-01"))
      origin.t1 <- as.Date(paste0(year - long, "-01-01"))

      t0.date <- origin.t0 + (t0 - 1)
      t1.date <- origin.t1 + (t1 - 1)

      # Date error handling
      if (t0.date > t1.date) {
        warning(sprintf("The '%s' phenological stage was associated with the date '%s' (row %i), exceeding the following stage date '%s' ('%s').", names(dur.cols)[j], t0.date, i, t1.date, names(dur.cols)[j+1]))

        if ( format(t0.date, "%d-%m") < format(t1.date, "%d-%m") ) {

          if(!asked & !reply2){
            if (!reply2) {
              full.prompt1 <- sprintf("Correct the year to the same as the next stage? (i.e., %s -> %s) (yes/no): ", format(t0.date, "%Y"), format(t1.date, "%Y"))
              reply1 <- base::readline(prompt = full.prompt1)
              reply1 <- if (reply1 %in% c("yes", "y")) { TRUE } else { FALSE}

              if (!asked) {
                full.prompt2 <- sprintf("Remember choice and stop asking (i.e. %s) - this question will be asked once only - (yes/no): ", tolower(answer1))
                reply2 <- base::readline(prompt = full.prompt2)
                reply2 <- if (reply2 %in% c("yes", "y")) { TRUE } else { FALSE}

                asked <- TRUE
              }
            }
          }

        } else {
          reply1 <- FALSE
          no.correction <- TRUE
        }


        if (reply1) {
          message("'Yes' - Year corrected and calculation performed.")
          t0.date <- as.Date(paste(format(t0.date, "%d-%m"), format(t1.date, "%Y"), sep = "-"), format = "%d-%m-%Y")

        } else {
          if (no.correction) {
            message("No correction performed - uses NA - Skipped. Please check data.")
          } else {
            message("'No' - No correction uses NA - Skipped.")
          }

          relative.error <- setNames(rep(0, length(days.months)), names(days.months))
          relative.error[relative.error == 0] <- NA

          # Built result row
          result.row <- data.frame(
            data[i, c(col.crop.id, col.crop.category, col.crop.label, t1.stage.DOY, t2.stage.DOY, cultiv.duration), drop = FALSE],
            t1.t2.group = group.conter,
            Phenological.order = j,
            Phenological.stage = sub(paste0("_", unit, "$"), "", stage),
            PS.Duration = dur.cols[[j]],
            t(relative.error),
            stringsAsFactors = FALSE
          )

          row.counter <- row.counter + 1
          result.list[[row.counter]] <- result.row

          next
        }
      }

      # All the day between t0 and t1
      all.dates <- seq(t0.date, t1.date, by = "day")
      date.formats <- format(all.dates, "%b_%Y")

      # Count number of days per month
      monthly.counts <- table(factor(date.formats, levels = unique(date.formats)))


      # Proportion of days per month for each phenological stage
      common.months <- intersect(names(monthly.counts), names(days.months)) # month during which the stage is
      relative <- setNames(rep(0, length(days.months)), names(days.months)) # initiate the vector
      relative[common.months] <- monthly.counts[common.months] / days.months[common.months] # relative occupation of the month (10 out of 30 -> 0.33)
      relative <- round(relative, digits = digits) # round ratio

      # Built result row
      result.row <- data.frame(
        data[i, c(col.crop.id, col.crop.category, col.crop.label, t1.stage.DOY, t2.stage.DOY, cultiv.duration), drop = FALSE],
        t1.t2.group = group.conter,
        Phenological.order = j,
        Phenological.stage = sub(paste0("_", unit, "$"), "", stage),
        PS.Duration = dur.cols[[j]],
        t(relative),
        stringsAsFactors = FALSE
      )

      row.counter <- row.counter + 1
      result.list[[row.counter]] <- result.row
    }
    group.conter <- group.conter + 1
  }

  result.df <- do.call(rbind, result.list[1:row.counter])

  # Convert some column to numeric
  numeric.cols <- c("Duration_days", "Phenological.order", "PS.Duration", names(relative))
  result.df[numeric.cols] <- lapply(result.df[numeric.cols], as.numeric)

  # convert some column to character
  char.cols <- c(col.crop.category, col.crop.label, "Phenological.stage")
  result.df[char.cols] <- lapply(result.df[char.cols], as.character)

  # Reset row names
  rownames(result.df) <- NULL


  # saving
  if (!missing(save.dir)) {
    # Construct filename
    id <- result.row[[col.crop.id]][1]
    file.name <- paste("PhenologicalStageMonthlyDuration", id, year, sep = "_")

    if (!is.null(note)) {
      file.name <- paste(file.name, note, sep = "_")
    }
    file.path <- file.path(save.dir, paste0(file.name, ".csv"))

    utils::write.table(result.df, paste0(save.dir, file.name, ".csv"), sep = ";", row.names = FALSE, fileEncoding = fileEncoding)
  }

  return(result.df)
}
