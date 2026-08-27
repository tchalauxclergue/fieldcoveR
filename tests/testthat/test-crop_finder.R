
test_that("crop.finder()", {

  data <- data.frame(
    "Category" = c("Winter crop", "Spring crop", "Row crop", "Winter crop"),
    "Group"    = c("Small grain", "Small grain", "Field pea", "Small grain"),
    "Crop"     = c("Wheat",       "Spelt",       "Field pea", "Wheat 2"),
    "F"        = c("01-Oct",      "15-Oct",      "20-Oct",    "01/10")
  )

  cols.1 <- c("Category", "Group", "Crop")
  cols.2 <- c("Category", "Group")

  vals.1 <- c("Winter crop", "Small grain", "Wheat")
  vals.2 <- c("Winter crop", "Small grain")
  vals.3 <- c("Winter crop", "Small grain", "Barley")

  # expected results
  expected.resu.1 <- data.frame(
    "Category" = "Winter crop",
    "Group"    = "Small grain",
    "Crop"     = "Wheat",
    "F"        = "01-Oct"
    )

  expected.resu.2 <- data.frame(
    "Category" = c("Winter crop", "Winter crop"),
    "Group"    = c("Small grain", "Small grain"),
    "Crop"     = c("Wheat", "Wheat 2"),
    "F"        = c("01-Oct", "01/10")
    )
  row.names(expected.resu.2) <- NULL

  expected.resu.3 <- NULL

  ## TESTS ##
  # normal test
  expect_equal(
    object = fieldcoveR::crop.finder(
      data = data,
      columns = cols.1,
      values = vals.1,
    ),
    expected = expected.resu.1
  )
  # mutliple results
  expect_equal(
    object = fieldcoveR::crop.finder(
      data = data,
      columns = cols.2,
      values = vals.2,
      single.mode = FALSE
    ),
    expected = expected.resu.2
  )
  # ignore.no.match
  expect_equal(
    object = fieldcoveR::crop.finder(
      data = data,
      columns = cols.1,
      values = vals.3,
      ignore.no.match = TRUE
    ),
    expected = expected.resu.3
  )
})
