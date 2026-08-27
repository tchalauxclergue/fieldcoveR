test_that("calendar.to.DOY()", {
  expect_equal(object = fieldcoveR::calendar.to.DOY("10-Apr", 1997, format = "%d-%b"), expected = 100)
  expect_equal(object = fieldcoveR::calendar.to.DOY("10-Apr 1997", 1997, format = "%d-%b %y"), expected = 100)
  expect_equal(object = fieldcoveR::calendar.to.DOY("27/01",  2000, format = "%d/%m"), expected = 27)
  expect_equal(object = fieldcoveR::calendar.to.DOY("27/01 2000",  2000, format = "%d/%m"), expected = 27)
})
