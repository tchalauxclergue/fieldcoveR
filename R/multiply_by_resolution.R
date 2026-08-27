#' Multiply two period-indexed vectors element-wise
#'
#' Multiplies \code{x} and \code{y} period-by-period (e.g. SLR and REI values
#' per month to obtain a per-period C-factor). If both are named, their names
#' must match exactly (same periods, same order); if either is unnamed, both
#' are matched by position against period labels generated from
#' \code{resolution}/\code{year}.
#'
#' @param x,y Numeric vectors of equal length to multiply together.
#' @param resolution Character. Temporal resolution used to generate period
#'   labels when \code{x}/\code{y} are unnamed, one of \code{"day"},
#'   \code{"week"}, \code{"2-week"}, \code{"month"}, \code{"2-month"},
#'   \code{"4-month"}, \code{"6-month"}, or \code{"year"}. Matched via
#'   \code{match.arg()}.
#' @param year Single numeric. Year used to generate period labels; required
#'   only when \code{x}/\code{y} are unnamed.
#' @param round.digits Integer. Decimal places to round the result to
#'   (default \code{2}).
#' @param na.rp Logical. If \code{FALSE} (default), \code{NA} values in
#'   \code{x}/\code{y} are replaced with \code{0} before multiplying.
#'
#' @return Named numeric vector, \code{x * y} per period.
#'
#' @seealso \code{\link{period.labeller}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
multiply.by.resolution <- function(
    x,
    y,
    resolution    = c("day", "week", "2-week", "month", "2-month", "4-month", "6-month", "year"),
    year,
    round.digits  = 2,
    na.rp         = FALSE
){

  # ----- Input validation -----

  resolution <- match.arg(resolution)

  if (!is.numeric(x)) stop("`x` must be a numeric vector.")
  if (!is.numeric(y)) stop("`y` must be a numeric vector.")

  if (length(x) != length(y)) {
    stop(sprintf(
      "`x` and `y` must have the same length (got %d and %d).",
      length(x), length(y)
    ))
  }

  # ----- Determine / validate labels -----

  x.named <- !is.null(names(x))
  y.named <- !is.null(names(y))

  if (x.named && y.named) {

    if (!identical(names(x), names(y))) {
      stop("`x` and `y` are both named but their names differ. Names must be identical and in the same order.")
    }

  } else {

    if (missing(year)) {
      stop("`x` and/or `y` are unnamed: `year` must be provided to generate period labels from `resolution`.")
    }

    labels <- fieldcoveR::period.labeller(
      year       = year,
      resolution = resolution,
      type       = "label"
      )

    if (length(labels) != length(x)) {
      stop(sprintf(
        "Generated labels for resolution '%s' and year %d have length %d, ",
        resolution, year, length(labels)
      ), sprintf(
        "but `x`/`y` have length %d. Lengths must match.",
        length(x)
      ))
    }

    names(x) <- labels
    names(y) <- labels
  }

  # ----- NA handling -----

  if (!na.rp) {
    x[is.na(x)] <- 0
    y[is.na(y)] <- 0
  }

  # ----- Multiply -----

  result <- x * y
  names(result) <- names(x)

  # round
  result <- round(result, digits = round.digits)

  return(result)
}
