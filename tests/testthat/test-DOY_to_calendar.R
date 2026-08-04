
# Note: the package default format "%d-%b" is locale-dependent ("Apr" vs
# "avr."), so these tests use the locale-independent "%Y-%m-%d".

test_that("DOY.to.calendar() converts day-of-year to a calendar date", {

  testthat::expect_equal(DOY.to.calendar(1,   2025, "%Y-%m-%d"), "2025-01-01")
  testthat::expect_equal(DOY.to.calendar(32,  2025, "%Y-%m-%d"), "2025-02-01")
  testthat::expect_equal(DOY.to.calendar(365, 2025, "%Y-%m-%d"), "2025-12-31")
})


test_that("DOY.to.calendar() accounts for leap years", {

  # day 60 is 1 March in a common year, but 29 February in a leap year
  testthat::expect_equal(DOY.to.calendar(60,  2025, "%Y-%m-%d"), "2025-03-01")
  testthat::expect_equal(DOY.to.calendar(60,  2024, "%Y-%m-%d"), "2024-02-29")
  testthat::expect_equal(DOY.to.calendar(366, 2024, "%Y-%m-%d"), "2024-12-31")
})


test_that("DOY.to.calendar() is vectorised and honours 'to.format'", {

  testthat::expect_equal(
    DOY.to.calendar(c(1, 32, 365), 2025, "%Y-%m-%d"),
    c("2025-01-01", "2025-02-01", "2025-12-31")
  )

  testthat::expect_equal(DOY.to.calendar(100, 1997, "%d/%m/%Y"), "10/04/1997")
  testthat::expect_equal(DOY.to.calendar(100, 1997, "%m-%d"),    "04-10")
})


test_that("DOY.to.calendar() round-trips with calendar.to.DOY()", {

  doy <- c(1, 60, 200, 365)

  testthat::expect_equal(
    as.integer(calendar.to.DOY(
      DOY.to.calendar(doy, 2025, "%Y-%m-%d"),
      2025,
      format = "%Y-%m-%d"
    )),
    as.integer(doy)
  )
})


test_that("DOY.to.calendar() validates its arguments", {

  testthat::expect_error(DOY.to.calendar("101", 2025), "numeric vector")
  testthat::expect_error(DOY.to.calendar(101, c(2024, 2025)), "single integer")
  testthat::expect_error(DOY.to.calendar(101, 2025.5), "single integer")
  testthat::expect_error(DOY.to.calendar(101, 2025, to.format = c("%Y", "%m")), "single character")
})
