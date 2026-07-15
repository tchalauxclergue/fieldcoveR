#' Multiply two aggregated series sharing the same time resolution
#'
#' @description
#' Multiplies two numeric vectors (typically SLR and REI values aggregated
#' by \code{aggregate.by.resolution()}) element-by-element, after verifying
#' that they share the same length and the same period labels.
#'
#' @param x Named numeric vector (e.g. SLR values). If unnamed, labels are
#'   generated from \code{resolution} and \code{year}.
#' @param y Named numeric vector (e.g. REI values). If unnamed, labels are
#'   generated from \code{resolution} and \code{year}.
#' @param resolution One of \code{"day"}, \code{"week"}, \code{"2-week"},
#'   \code{"month"}, \code{"2-month"}, \code{"4-month"}, \code{"6-month"},
#'   \code{"year"}. Used only to generate labels when \code{x} and/or
#'   \code{y} are unnamed.
#' @param year Single numeric value giving the calendar year, used to
#'   generate period labels when needed (see \code{resolution}).
#' @param round.digits Integer. Number of decimal digits to round aggregated
#'   values to. Default \code{2}.
#' @param na.rp Logical. If \code{TRUE}(default), \code{NA} values in \code{x} are
#'   replaced resolution \code{0}before aggregation (so they contribute to, rather than
#'   being excluded from, the summary). If \code{FALSE}, \code{NA}s are left as-is.
#'
#' @details
#' Validation performed:
#' \itemize{
#'   \item \code{x} and \code{y} must both be numeric.
#'   \item \code{length(x)} must equal \code{length(y)}.
#'   \item If both \code{x} and \code{y} are named, their names must be
#'     identical (same labels, same order); an error is raised otherwise.
#'   \item If either \code{x} or \code{y} is unnamed, labels are generated
#'     via \code{generate.period.labels(year, resolution)} and assigned to
#'     both vectors. The length of the generated labels must match
#'     \code{length(x)}.
#' }
#'
#' @return A named numeric vector of the same length as \code{x} and
#'   \code{y}, containing the element-wise product \code{x * y}, with names
#'   equal to the (validated or generated) period labels.
#'
#' @examples
#' \dontrun{
#' slr <- c(w1 = 1.2, w2 = 0.9, w3 = 1.5)
#' rei <- c(w1 = 10,  w2 = 8,   w3 = 12)
#' multiply.by.resolution(slr, rei)
#'
#' # Unnamed vectors: labels generated from resolution/year
#' multiply.by.resolution(x = runif(52), y = runif(52),
#'                         resolution = "week", year = 2026)
#' }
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

    labels <- CoveR::period.labeller(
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
