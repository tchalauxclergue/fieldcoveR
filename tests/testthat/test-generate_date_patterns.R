
test_that("generate.date.patterns() builds the expected file-name patterns", {

  # ----- Monthly patterns, default "_" separator -----

  testthat::expect_equal(
    generate.date.patterns(year = 2025, resolution = "month"),
    sprintf("2025_%02d", 1:12)
  )

  # ----- The separator is configurable -----

  testthat::expect_equal(
    generate.date.patterns(year = 2025, resolution = "month", sep = "-"),
    sprintf("2025-%02d", 1:12)
  )

  # ----- n-month blocks keep only the first month of each block -----

  testthat::expect_equal(generate.date.patterns(2025, "2-month"), sprintf("2025_%02d", c(1, 3, 5, 7, 9, 11)))
  testthat::expect_equal(generate.date.patterns(2025, "3-month"), sprintf("2025_%02d", c(1, 4, 7, 10)))
  testthat::expect_equal(generate.date.patterns(2025, "4-month"), sprintf("2025_%02d", c(1, 5, 9)))
  testthat::expect_equal(generate.date.patterns(2025, "6-month"), sprintf("2025_%02d", c(1, 7)))

  # ----- Counts per resolution -----

  testthat::expect_length(generate.date.patterns(2025, "week"),   52)
  testthat::expect_length(generate.date.patterns(2025, "2-week"), 26)
  testthat::expect_length(generate.date.patterns(2025, "day"),    365)
  testthat::expect_length(generate.date.patterns(2024, "day"),    366)   # leap year

  # ----- Daily patterns carry the full date -----

  daily <- generate.date.patterns(2025, "day")
  testthat::expect_equal(daily[[1]],   "2025_01_01")
  testthat::expect_equal(daily[[365]], "2025_12_31")

  # ----- "year" returns the year itself -----

  testthat::expect_equal(generate.date.patterns(2025, "year"), 2025)
})


test_that("generate.date.patterns() agrees with period.labeller() at monthly resolution", {

  # 'compute.fields.Cfactor()' builds its expected column names from
  # generate.date.patterns(sep = "-"), while the values are actually named by
  # period.labeller() - so the two must line up.
  testthat::expect_equal(
    generate.date.patterns(2025, "month", sep = "-"),
    period.labeller(2025, "month", "unique")
  )
})


test_that("generate.date.patterns() validates its arguments", {

  testthat::expect_error(generate.date.patterns(year = "2025", resolution = "month"), "must be numeric")
  testthat::expect_error(generate.date.patterns(year = 2025, resolution = "fortnight"))
})
