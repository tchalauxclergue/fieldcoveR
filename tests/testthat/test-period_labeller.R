
test_that("period.labeller() returns the expected labels per resolution", {

  # ----- Monthly labels are zero-padded "YYYY-MM" -----

  testthat::expect_equal(
    period.labeller(year = 2025, resolution = "month", type = "unique"),
    sprintf("2025-%02d", 1:12)
  )

  # ----- Number of periods per resolution (2025: 365 days) -----

  testthat::expect_equal(period.labeller(2025, "day",     "duration"), 365)
  testthat::expect_equal(period.labeller(2025, "week",    "duration"), 53)   # 52 full weeks + day 365
  testthat::expect_equal(period.labeller(2025, "2-week",  "duration"), 27)
  testthat::expect_equal(period.labeller(2025, "month",   "duration"), 12)
  testthat::expect_equal(period.labeller(2025, "2-month", "duration"), 6)
  testthat::expect_equal(period.labeller(2025, "3-month", "duration"), 4)
  testthat::expect_equal(period.labeller(2025, "4-month", "duration"), 3)
  testthat::expect_equal(period.labeller(2025, "6-month", "duration"), 2)
  testthat::expect_equal(period.labeller(2025, "year",    "duration"), 1)

  # ----- n-month blocks are labelled by their FIRST month -----

  testthat::expect_equal(period.labeller(2025, "2-month", "unique"), paste0("2025-", c(1, 3, 5, 7, 9, 11)))
  testthat::expect_equal(period.labeller(2025, "3-month", "unique"), paste0("2025-", c(1, 4, 7, 10)))
  testthat::expect_equal(period.labeller(2025, "6-month", "unique"), paste0("2025-", c(1, 7)))

  # ----- One label per day, and 'unique' is those labels de-duplicated -----

  labels.month <- period.labeller(2025, "month", "label")

  testthat::expect_length(labels.month, 365)
  testthat::expect_type(labels.month, "character")
  testthat::expect_equal(unique(labels.month), period.labeller(2025, "month", "unique"))
  testthat::expect_equal(sum(labels.month == "2025-01"), 31)
  testthat::expect_equal(sum(labels.month == "2025-02"), 28)
})


test_that("period.labeller() accounts for leap years", {

  testthat::expect_length(period.labeller(2024, "month", "label"), 366)
  testthat::expect_equal(sum(period.labeller(2024, "month", "label") == "2024-02"), 29)

  testthat::expect_equal(period.labeller(2024, "day",  "duration"), 366)
  testthat::expect_equal(period.labeller(2024, "week", "duration"), 53)

  # the number of months never changes
  testthat::expect_equal(period.labeller(2024, "month", "duration"), 12)
})


test_that("period.labeller() validates its arguments", {

  testthat::expect_error(period.labeller(year = "2025", resolution = "month"), "single numeric")
  testthat::expect_error(period.labeller(year = c(2024, 2025), resolution = "month"), "single numeric")
  testthat::expect_error(period.labeller(year = 2025, resolution = "fortnight"))
  testthat::expect_error(period.labeller(year = 2025, resolution = "month", type = "everything"))
})
