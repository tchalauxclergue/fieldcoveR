#' Compute period-relative shares of an annual total
#'
#' Aggregates \code{x} to the requested \code{resolution} (if not already at
#' that resolution) and expresses each period's aggregated value as a fraction
#' of the annual total. Used, for example, to turn daily rainfall erosivity
#' into a relative erosivity index (REI) per period.
#'
#' @param x Numeric vector. Either a full-year daily series, or an
#'   already-aggregated named vector at \code{resolution} (names must match
#'   the period labels produced by \code{\link{period.labeller}}).
#' @param year Single numeric. Year that \code{x} spans.
#' @param resolution Character. Target temporal resolution, one of
#'   \code{"day"}, \code{"week"}, \code{"2-week"}, \code{"month"},
#'   \code{"2-month"}, \code{"4-month"}, \code{"6-month"}, or \code{"year"}.
#'   Matched via \code{match.arg()}.
#' @param aggregate.FUN Function used to aggregate \code{x} within each
#'   period, if not already aggregated (default \code{sum}).
#' @param round.digits Integer. Decimal places to round relative values to
#'   (default \code{2}).
#' @param na.rp Logical. If \code{FALSE} (default), \code{NA} values in
#'   \code{x} are replaced with \code{0} before aggregating.
#' @param return.simp Logical. If \code{TRUE} (default), returns only the
#'   relative values; if \code{FALSE}, also returns the aggregated values.
#'
#' @return
#'   If \code{return.simp = TRUE}: a named numeric vector of relative values
#'   (each period's share of the annual total; \code{NA} if the annual total
#'   is zero).
#'
#'   If \code{return.simp = FALSE}: a list with \code{aggregated} (the
#'   per-period aggregated values) and \code{relative} (as above).
#'
#' @seealso \code{\link{aggregate.by.resolution}}, \code{\link{period.labeller}}
#'
#' @author Thomas Chalaux-Clergue
#'
#' @export
relative.by.resolution <- function(
    x,
    year,
    resolution    = c("day", "week", "2-week", "month", "2-month", "4-month", "6-month", "year"),
    aggregate.FUN = sum,
    round.digits  = 2,
    na.rp         = FALSE,
    return.simp   = TRUE
){

  # ----- Input validation -----

  resolution <- match.arg(resolution)

  if (!is.numeric(x)) stop("`x` must be a numeric vector.")

  if (missing(year) || length(year) != 1 || !is.numeric(year)) {
    stop("`year` must be a single numeric value.")
  }
  if (!is.function(aggregate.FUN)) {
    stop("`aggregate.FUN` must be a function.")
  }

  # ----- NA handling on raw input -----

  if (!na.rp) {
    x[is.na(x)] <- 0
  }

  # ----- Determine whether `x` is already at target resolution -----

  expected.labels <- fieldcoveR::period.labeller(
    year       = year,
    resolution = resolution,
    type       = "label"
    )

  expected.labels.unique <- unique(expected.labels)

  if (!setequal(names(x), expected.labels.unique)) { stop("Error: 'Labels from 'x' are not the expected ones (e.g. ", names(x)[1], " != ", expected.labels.unique[1], ")" ) }

  already.aggregated <- !is.null(names(x)) &&
    length(x) == length(expected.labels.unique) &&
    setequal(names(x), expected.labels.unique)

  if (already.aggregated) {
    # reorder to match expected chronological order
    x.agg <- x[expected.labels.unique]
  } else {
    # aggregate finer-resolution `x` up to `resolution`
    x.agg <- fieldcoveR::aggregate.by.resolution(
      x            = x,
      year         = year,
      resolution   = resolution,
      FUN          = aggregate.FUN,
      round.digits = round.digits,   # no premature rounding before ratio computation
      na.rp        = na.rp
    )
  }

  # ----- Annual total & relative values -----

  annual.total <- sum(x.agg, na.rm = TRUE)

  if (annual.total == 0 || is.na(annual.total)) {
    warning("Annual total is zero (or NA): relative values set to NA.")
    relative <- rep(NA_real_, length(x.agg))
  } else {
    relative <- x.agg / annual.total
  }

  names(relative) <- names(x.agg)

  # round
  relative <- round(relative, digits = round.digits)


  # ----- Output -----

  if (return.simp) {
    result <- relative
  } else {
    result <- list(
      "aggregated" = x.agg,
      "relative"   = relative
    )
  }

  return(result)
}
