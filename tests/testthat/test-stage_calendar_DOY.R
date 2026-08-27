
test_that("stage.calendar.DOY()", {

  stage.labels <- c("F", "SB", "P10PrC", "P50PrC", "P75PrC", "H")
  stage.dates.1 <- c("2014-09-28", "2014-10-05", "2014-11-09", "2015-03-12", "2015-04-01", "2015-07-26")
  names(stage.dates.1) <- stage.labels

  year <- 2025
  period.focus <- "harvest"

  # Results
  expected.resu.1 <- list(
    calendar = c(
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P50PrC", "P50PrC",
      "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC",
      "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
      "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
      "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H"
    ),
    year = 2015
  )

  expected.resu.2 <- list(
    calendar = c(
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, "F", "F", "F", "F", "F", "F", "F", "SB",
      "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB",
      "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB",
      "SB", "SB", "SB", "SB", "SB", "SB", "SB", "SB", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
      "P10PrC", "P10PrC"
    ),
    year = 2014
  )

  expected.resu.3 <- c(
    "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
    "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
    "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
    "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
    "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
    "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
    "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC",
    "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P10PrC", "P50PrC", "P50PrC",
    "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC",
    "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC", "P50PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC",
    "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "P75PrC", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H",
    "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H", "H"
  )



  ## TESTS ##
  # Harvest
  expect_equal(
    object = fieldcoveR::stage.calendar.DOY(
      stage.dates = stage.dates.1,
      year = year,
      period.focus = "harvest",
      stage.labels = stage.labels,
      stage.start = "SB",
      stage.end = "H",
      date.format  = "%Y-%m-%d",
      return.year = TRUE,
      verbose = FALSE
    ),
    expected = expected.resu.1
  )
  # Preparation
  expect_equal(
    object = fieldcoveR::stage.calendar.DOY(
      stage.dates = stage.dates.1,
      year = year,
      period.focus = "preparation",
      stage.labels = stage.labels,
      stage.start = "SB",
      stage.end = "H",
      date.format  = "%Y-%m-%d",
      return.year = TRUE,
      verbose = FALSE
    ),
    expected = expected.resu.2
  )
  # no year
  expect_equal(
    object = fieldcoveR::stage.calendar.DOY(
      stage.dates = stage.dates.1,
      year = year,
      period.focus = "harvest",
      stage.labels = stage.labels,
      stage.start = "SB",
      stage.end = "H",
      date.format  = "%Y-%m-%d",
      return.year = FALSE,
      verbose = FALSE
    ),
    expected = expected.resu.3
  )
})
