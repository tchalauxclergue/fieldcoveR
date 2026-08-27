#' Fill a stage calendar with values per stage
#'
#' Replaces each day of a stage-label calendar (as produced by
#' \code{\link{stage.calendar.DOY}}) with the value associated with its stage
#' in \code{filling.stages}. \code{NA} stage labels propagate as \code{NA}.
#'
#' @param stage.calendar Character vector of per-day stage labels.
#' @param filling.stages Named numeric (or coercible) vector giving the value
#'   to use for each stage label. Names must match the labels used in
#'   \code{stage.calendar}.
#' @param unnamed Logical. If \code{TRUE}, strips names from the result
#'   (default \code{FALSE}).
#' @param integer.val Logical. If \code{TRUE}, coerces the result to integer
#'   (default \code{FALSE}).
#' @param strict Logical. If \code{TRUE} (default), stops with an error when
#'   \code{stage.calendar} contains a label not found in \code{filling.stages}.
#'   If \code{FALSE}, such days are filled with \code{NA} instead.
#'
#' @return
#'   A vector the same length as \code{stage.calendar}, with each day's stage
#'   label replaced by its corresponding value from \code{filling.stages}.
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
