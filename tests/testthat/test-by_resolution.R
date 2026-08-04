
# The three "by resolution" helpers form the aggregation chain behind the
# C-factor: aggregate SLR / erosivity per period, turn erosivity into a
# relative index (REI), then multiply the two.

test_that("aggregate.by.resolution() groups a daily series into periods", {

  daily <- rep(1, 365)

  monthly <- aggregate.by.resolution(daily, year = 2025, resolution = "month", FUN = sum)

  # NOTE: the result comes from tapply() and is a 1-D *array*, so comparisons
  # go through as.vector() (unname() would leave the 'dim' attribute behind).

  # summing ones per month gives the number of days in each month
  testthat::expect_equal(as.vector(monthly), as.vector(days.in.months(2025)))
  testthat::expect_equal(names(monthly), period.labeller(2025, "month", "unique"))

  # the mean of a constant series is that constant, whatever the resolution
  testthat::expect_true(all(aggregate.by.resolution(rep(2, 365), 2025, "month", FUN = mean) == 2))

  # a whole year aggregates to a single value
  testthat::expect_length(aggregate.by.resolution(daily, 2025, "year", FUN = sum), 1)
  testthat::expect_equal(as.vector(aggregate.by.resolution(daily, 2025, "year", FUN = sum)), 365)

  # leap years are handled
  testthat::expect_equal(
    as.vector(aggregate.by.resolution(rep(1, 366), 2024, "month", FUN = sum)),
    as.vector(days.in.months(2024))
  )
})


test_that("aggregate.by.resolution() replaces NA and validates the series length", {

  daily <- rep(1, 365)
  daily[1:5] <- NA

  # na.rp = TRUE (default) turns NA into 0, so January loses 5 days
  monthly <- aggregate.by.resolution(daily, 2025, "month", FUN = sum)
  testthat::expect_equal(as.vector(monthly[1]), 26)

  # the series must cover exactly one year
  testthat::expect_error(aggregate.by.resolution(rep(1, 100), 2025, "month"), "must be indexed")
  testthat::expect_error(aggregate.by.resolution(rep(1, 366), 2025, "month"), "must be indexed")
  testthat::expect_error(aggregate.by.resolution("a", 2025, "month"), "numeric vector")
})


test_that("relative.by.resolution() expresses each period as a share of the year", {

  labels <- period.labeller(2025, "month", "unique")

  # all the erosivity falls in December
  only.dec <- stats::setNames(c(rep(0, 11), 100), labels)

  res <- relative.by.resolution(only.dec, year = 2025, resolution = "month",
                                round.digits = 4, return.simp = FALSE)

  testthat::expect_named(res, c("aggregated", "relative"))
  testthat::expect_equal(unname(res$relative), c(rep(0, 11), 1))
  testthat::expect_equal(unname(res$aggregated), unname(only.dec))

  # evenly split over two months
  half <- stats::setNames(c(50, 50, rep(0, 10)), labels)
  testthat::expect_equal(
    unname(relative.by.resolution(half, 2025, "month", round.digits = 4)),
    c(0.5, 0.5, rep(0, 10))
  )

  # the shares always add up to 1
  set.seed(1)
  random <- stats::setNames(runif(12, 1, 100), labels)
  testthat::expect_equal(sum(relative.by.resolution(random, 2025, "month", round.digits = 6)), 1,
                         tolerance = 1e-5)
})


test_that("relative.by.resolution() rejects labels that do not match the resolution", {

  wrong <- stats::setNames(rep(1, 12), paste0("month-", 1:12))
  testthat::expect_error(relative.by.resolution(wrong, 2025, "month"), "not the expected ones")

  # right labels, wrong year
  wrong.year <- stats::setNames(rep(1, 12), period.labeller(2024, "month", "unique"))
  testthat::expect_error(relative.by.resolution(wrong.year, 2025, "month"), "not the expected ones")
})


test_that("multiply.by.resolution() multiplies two period-indexed vectors", {

  labels <- period.labeller(2025, "month", "unique")

  slr <- stats::setNames(rep(0.5, 12), labels)   # SLR as a ratio
  rei <- stats::setNames(rep(1 / 12, 12), labels) # REI, evenly spread

  cfac <- multiply.by.resolution(slr, rei, round.digits = 4)

  testthat::expect_equal(names(cfac), labels)
  testthat::expect_equal(unname(cfac), rep(round(0.5 / 12, 4), 12))

  # the annual C-factor is the sum of the period-wise ones
  testthat::expect_equal(sum(cfac), 0.5, tolerance = 1e-3)
})


test_that("multiply.by.resolution() checks names and handles NA", {

  x <- stats::setNames(c(1, 2), c("a", "b"))
  y <- stats::setNames(c(3, 4), c("a", "b"))

  testthat::expect_equal(unname(multiply.by.resolution(x, y)), c(3, 8))

  # both named but with different names
  testthat::expect_error(
    multiply.by.resolution(x, stats::setNames(c(3, 4), c("a", "c"))),
    "names differ"
  )

  # different lengths
  testthat::expect_error(multiply.by.resolution(x, c(1, 2, 3)), "same length")

  # na.rp = FALSE (default) substitutes 0 for NA
  testthat::expect_equal(
    unname(multiply.by.resolution(stats::setNames(c(NA, 2), c("a", "b")), y)),
    c(0, 8)
  )
})
