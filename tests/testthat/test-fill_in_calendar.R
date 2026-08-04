
test_that("fill.in.calendar() replaces stage labels by their value", {

  calendar <- c("F", "F", "SB", "SB", "SB", "H")
  values   <- c("F" = 10, "SB" = 50, "H" = 90)

  filled <- fill.in.calendar(calendar, values)

  testthat::expect_equal(unname(filled), c(10, 10, 50, 50, 50, 90))
  testthat::expect_length(filled, length(calendar))

  # names follow the stage labels unless dropped
  testthat::expect_equal(names(filled), calendar)
  testthat::expect_null(names(fill.in.calendar(calendar, values, unnamed = TRUE)))

  # integer coercion
  int.filled <- fill.in.calendar(calendar, values, integer.val = TRUE)
  testthat::expect_type(int.filled, "integer")
  testthat::expect_equal(int.filled, as.integer(c(10, 10, 50, 50, 50, 90)))
})


test_that("fill.in.calendar() propagates NA days", {

  # days outside the cultivation cycle carry NA in the stage calendar
  calendar <- c(NA, "SB", NA, "H")
  values   <- c("SB" = 50, "H" = 90)

  filled <- fill.in.calendar(calendar, values, unnamed = TRUE)

  testthat::expect_equal(filled, c(NA, 50, NA, 90))
})


test_that("fill.in.calendar() honours 'strict' for unknown labels", {

  calendar <- c("F", "SB", "UNKNOWN")
  values   <- c("F" = 10, "SB" = 50)

  # strict = TRUE (default): an unmatched label is an error
  testthat::expect_error(fill.in.calendar(calendar, values), "not found in")

  # strict = FALSE: the unmatched day becomes NA, with a message
  testthat::expect_message(
    filled <- fill.in.calendar(calendar, values, strict = FALSE, unnamed = TRUE),
    "strict = FALSE"
  )
  testthat::expect_equal(filled, c(10, 50, NA))
})


test_that("fill.in.calendar() validates its arguments", {

  values <- c("F" = 10, "SB" = 50)

  testthat::expect_error(fill.in.calendar(character(0), values), "non-empty")
  testthat::expect_error(fill.in.calendar(c("F"), numeric(0)), "non-empty")

  # 'filling.stages' must be named
  testthat::expect_error(fill.in.calendar(c("F"), c(10, 50)), "must be named")

  # duplicated stage names are suspicious
  testthat::expect_warning(
    fill.in.calendar(c("F"), c("F" = 10, "F" = 20)),
    "duplicated names"
  )
})


test_that("fill.in.calendar() chains with stage.calendar.DOY() and aggregate.by.resolution()", {

  # a minimal, hand-built one-year stage calendar: SB from March, H in August
  calendar <- rep(NA_character_, 365)
  calendar[60:212]  <- "SB"
  calendar[213:230] <- "H"

  slr <- c("SB" = 20, "H" = 80)   # SLR in %

  calendar.slr <- fill.in.calendar(calendar, slr, unnamed = TRUE, integer.val = TRUE)

  testthat::expect_length(calendar.slr, 365)
  testthat::expect_equal(sum(is.na(calendar.slr)), 365 - (230 - 60 + 1))

  # the filled calendar feeds straight into the aggregation step
  monthly <- aggregate.by.resolution(calendar.slr, year = 2025, resolution = "month", FUN = mean)

  testthat::expect_length(monthly, 12)
  testthat::expect_equal(names(monthly), period.labeller(2025, "month", "unique"))
  # January is entirely outside the cycle -> NA replaced by 0 (na.rp = TRUE)
  testthat::expect_equal(as.vector(monthly[1]), 0)
})
