#' Compute relative erosivity (or any relative measure) by time resolution
#'
#' @description
#' Computes the relative contribution of each period (day, week, month, etc.)
#' to the annual total of \code{x}. Typically used to derive the Relative
#' Erosivity Index (REI) from period-aggregated rainfall erosivity (EI)
#' values, but applicable to any additive numeric variable.
#'
#' If \code{x} is not already aggregated at \code{resolution}
#' (i.e. its names do not match the expected period labels), it is first
#' aggregated internally via \code{\link{aggregate.by.resolution}} using
#' \code{aggregate.FUN}.
#'
#' @param x A numeric vector, ideally named with period labels consistent
#'   with \code{resolution} and \code{year} (see
#'   \code{\link{generate.period.labels}}). May also be a finer-resolution
#'   vector (e.g. daily), in which case it is aggregated first.
#' @param year Single numeric value giving the calendar year (used to
#'   generate/validate period labels and to build the aggregation, if
#'   needed).
#' @param resolution One of \code{"day"}, \code{"week"}, \code{"2-week"},
#'   \code{"month"}, \code{"2-month"}, \code{"4-month"}, \code{"6-month"},
#'   \code{"year"}. Target resolution at which relative values are computed.
#' @param aggregate.FUN Function used to aggregate \code{x} to
#'   \code{resolution} if it is not already at that resolution. Default
#'   \code{sum}, appropriate for additive quantities such as erosivity.
#' @param round.digits Integer. Number of decimal digits to round aggregated
#'   values to. Default \code{2}.
#' @param na.rp Logical. If \code{TRUE} (default), \code{NA} values in \code{x} are
#'   replaced resolution \code{0} before aggregation (so they contribute to, rather than
#'   being excluded from, the summary). If \code{FALSE}, \code{NA}s are left as-is.
#' @param return.vec Logical. If \code{TRUE} (default), returns a named
#'   numeric vector of relative values (period label = name). If
#'   \code{FALSE}, returns a data frame with columns \code{period},
#'   \code{value} (aggregated \code{x}), and \code{relative} (proportion
#'   of annual total, in percent).
#'
#' @return Either a named numeric vector (percentages, summing to 100
#'   across the year) or a data frame, depending on \code{return.vec}.
#'
#' @details
#' Relative values are expressed as **percentages** of the annual total:
#' \deqn{REI_i = 100 \times x_i / \sum_j x_j}
#'
#' The annual total is always computed over the **full year**, regardless of
#' \code{resolution}: e.g. for \code{resolution = "month"}, each of the 12
#' monthly relative values sums to 100 across the year.
#'
#' @seealso \code{\link{aggregate.by.resolution}},
#'   \code{\link{generate.period.labels}}
#'
#' @examples
#' \dontrun{
#' monthly.erosivity <- c(
#'   "2015-01" = 76, "2015-02" = 76, "2015-03" = 30, "2015-04" = 2,
#'   "2015-05" = 2,  "2015-06" = 2,  "2015-07" = 2,  "2015-08" = 4,
#'   "2015-09" = 4,  "2015-10" = 4,  "2015-11" = 4,  "2015-12" = 4
#' )
#'
#' relative.by.resolution(
#'   x             = monthly.erosivity,
#'   year          = 2015,
#'   resolution    = "month",
#'   aggregate.FUN = sum,
#'   na.rm         = FALSE,
#'   return.vec    = TRUE
#' )
#' }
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

  expected.labels <- CoveR::period.labeller(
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
    x.agg <- CoveR::aggregate.by.resolution(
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
