#' Fill a Stage Calendar with Custom Values
#'
#' Replaces stage labels in a calendar (e.g. as produced by
#' [stage.calendar.DOY()]) with corresponding values supplied in
#' `filling.stages`, matched by name.
#'
#' @param stage.calendar A vector of stage labels (character), typically the
#'   output of [stage.calendar.DOY()]. May contain `NA` (e.g. days before the
#'   first stage), which propagate as `NA` in the output.
#' @param filling.stages A named vector giving the replacement value for each
#'   stage label. Names must match the labels used in `stage.calendar`.
#' @param unnamed Logical. If `TRUE`, strips names from the output. Default
#'   `FALSE`.
#' @param integer.val Logical. If `TRUE`, coerces the output to integer.
#'   Default `FALSE`.
#' @param strict Logical. If `TRUE` (default), an error is raised if some
#'   labels in `stage.calendar` are missing from `filling.stages`. If `FALSE`,
#'   missing labels are allowed and filled as `NA` (a message lists which
#'   labels were left unmatched). Use with caution: setting `strict = FALSE`
#'   disables the safeguard against typos or incomplete `filling.stages`.
#'
#' @return A vector of the same length as `stage.calendar`, with labels
#'   replaced by their corresponding values from `filling.stages`.
#'
#' @examples
#' stage.calendar <- c("F", "F", "SB", "SB", "H", NA)
#' filling.stages <- c(F = 1, SB = 2, H = 3)
#' fill.in.calendar(stage.calendar, filling.stages)
#'
#' # Partial filling
#' filling.stages2 <- c(F = 1, SB = 2)
#' fill.in.calendar(stage.calendar, filling.stages2, strict = FALSE)
#'
#' @seealso [stage.calendar.DOY()]
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
fill.in.calendar <- function(
    stage.calendar,
    filling.stages,
    unnamed     = FALSE,
    integer.val = FALSE,
    strict      = TRUE
){

  # ----- Input validation -----

  if (missing(stage.calendar) || length(stage.calendar) == 0) {
    stop("`stage.calendar` must be a non-empty vector of stage labels.")
  }
  if (missing(filling.stages) || length(filling.stages) == 0) {
    stop("`filling.stages` must be a non-empty named vector.")
  }
  if (is.null(names(filling.stages)) || any(names(filling.stages) == "")) {
    stop("`filling.stages` must be named, with names matching the labels used in `stage.calendar`.")
  }
  if (anyDuplicated(names(filling.stages))) {
    warning("`filling.stages` contains duplicated names. The first matching value will be used for each duplicated label.")
  }

  # Identify the distinct, non-NA labels actually used in stage.calendar
  used.labels <- unique(stage.calendar[!is.na(stage.calendar)])

  missing.labels <- setdiff(used.labels, names(filling.stages))

  if (length(missing.labels) > 0) {
    msg <- paste0(
      "The following stage labels in `stage.calendar` are not found in `filling.stages`: ",
      paste(missing.labels, collapse = ", "), "."
    )

    if (strict) {
      stop(
        msg,
        " Please check `filling.stages` names, or set `strict = FALSE` to allow partial filling (unmatched days will be returned as NA)."
      )
    } else {
      message(
        msg,
        " Since `strict = FALSE`, corresponding days will be set to NA in the output."
      )
    }
  }


  if (integer.val && !is.numeric(filling.stages)) {
    suppressWarnings(test.coerce <- as.integer(filling.stages))
    if (any(is.na(test.coerce) & !is.na(filling.stages))) {
      warning("`filling.stages` contains values that cannot be cleanly coerced to integer; some outputs may become NA.")
    }
  }


  # ----- Filling the calendar -----

  # Replace calendar with filling data (NA in stage.calendar propagates as NA)
  filled.calendar <- filling.stages[stage.calendar]

  if (unnamed) {
    filled.calendar <- unname(filled.calendar)
  }
  if (integer.val) {
    filled.calendar <- as.integer(filled.calendar)
  }


  # ----- RETURN -----

  return(filled.calendar)
}
