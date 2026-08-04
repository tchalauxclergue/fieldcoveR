
test_that("days.in.months() handles common and leap years", {

  common <- days.in.months(year = 2025)
  leap   <- days.in.months(year = 2024)

  testthat::expect_equal(unname(common), c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31))
  testthat::expect_equal(unname(leap),   c(31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31))

  testthat::expect_equal(sum(common), 365)
  testthat::expect_equal(sum(leap),   366)

  # centurial rule: 1900 is not a leap year, 2000 is
  testthat::expect_equal(unname(days.in.months(1900)[2]), 28)
  testthat::expect_equal(unname(days.in.months(2000)[2]), 29)
})


test_that("days.in.months() names its output as requested", {

  testthat::expect_equal(names(days.in.months(2025)), month.abb)
  testthat::expect_equal(names(days.in.months(2025, month.format = "text")), month.abb)
  testthat::expect_equal(names(days.in.months(2025, month.format = "num")), as.character(1:12))

  testthat::expect_equal(
    names(days.in.months(2025, month.label = paste0("M", 1:12))),
    paste0("M", 1:12)
  )
})


test_that("days.in.months() is consistent with period.labeller()", {

  for (yr in c(2024, 2025)) {
    labels <- period.labeller(yr, "month", "label")
    testthat::expect_equal(
      unname(as.integer(table(labels)[period.labeller(yr, "month", "unique")])),
      unname(days.in.months(yr))
    )
  }
})


test_that("days.in.months() validates its arguments", {
  testthat::expect_error(days.in.months(year = "2025"), "must be numeric")
})
