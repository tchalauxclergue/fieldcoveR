
# 'compute.rotations.Cfactor()' combines one field-level table per year into a
# single row per field. The year of each element can be given, carried by the
# list names, or - the case tested most here - read from the CSV file name, so
# that a bare 'list.files()' vector works without naming the years by hand.

# Copy the five example years into a temporary directory, renamed to the
# convention 'compute.fields.Cfactor.rotation.parallel()' saves under, and
# return the file paths (deliberately reversed so ordering has to be earned).
example.files.parallel.style <- function(note = "Glonn") {
  dir <- file.path(tempdir(), paste0("fieldcoveR-rot-", note))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  for (y in 2021:2025) {
    file.copy(
      system.file("extdata", paste0("example_field_merged_", y, ".csv"), package = "fieldcoveR"),
      file.path(dir, paste0("Cfactor_", y, "_merged_fields_", note, ".csv")),
      overwrite = TRUE
    )
  }
  rev(list.files(dir, pattern = paste0("_merged_fields_", note, ".csv"), full.names = TRUE))
}


test_that("a bare character vector of CSV paths is accepted", {

  files <- example.files.parallel.style()

  res <- suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor        = files,   # not a list: straight from list.files()
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    digits.Cfac       = 3,
    save.result       = FALSE,
    verbose           = FALSE
  ))

  # five fields, combined into five rows
  testthat::expect_equal(nrow(res), 5L)
  # the period is read from the file names, earliest to latest
  testthat::expect_true("rel.Cfac.rotation_2021-2025" %in% names(res))
})


test_that("the year is read from the file name and the period ordered", {

  files <- example.files.parallel.style()  # reversed on disk: 2025 ... 2021
  row <- function(res, id) res[match(id, res$field.id), ]

  res <- suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor        = files,
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    digits.Cfac       = 3,
    save.result       = FALSE,
    verbose           = FALSE
  ))

  # TCC000001 grows 210, 115, 131, 210, 115 across 2021..2025; the succession
  # must read in that order despite the files arriving newest-first
  testthat::expect_equal(
    row(res, "TCC000001")$rotation.crop_code,
    "210 > 115 > 131 > 210 > 115"
  )
  # the management practice is carried through, one entry per year
  testthat::expect_equal(
    row(res, "TCC000004")$rotation.management,
    paste(rep("conventional", 5), collapse = " > ")
  )
})


test_that("file-name years, list names and columns give the same result", {

  files <- example.files.parallel.style()

  from.files <- suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor        = files,
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    digits.Cfac = 3, save.result = FALSE, verbose = FALSE
  ))

  # the years spelt out as list names - taken verbatim over the file name
  named <- stats::setNames(
    as.list(files),
    as.character(2025:2021)  # matches the reversed file order
  )
  from.names <- suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor        = named,
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    digits.Cfac = 3, save.result = FALSE, verbose = FALSE
  ))

  testthat::expect_equal(from.names, from.files)

  # 'years' passed explicitly, in the same reversed order
  from.years <- suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor        = as.list(files),
    years             = 2025:2021,
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    digits.Cfac = 3, save.result = FALSE, verbose = FALSE
  ))
  testthat::expect_equal(from.years, from.files)
})


test_that("the example file names (no parallel prefix) still resolve", {

  # 'example_field_merged_2021.csv' has no 'Cfactor_' prefix, so the year is
  # taken from the first four-digit run - which still agrees with the column.
  files <- vapply(2021:2025, function(y) {
    system.file("extdata", paste0("example_field_merged_", y, ".csv"), package = "fieldcoveR")
  }, character(1))

  res <- suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor        = files,
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    digits.Cfac = 3, save.result = FALSE, verbose = FALSE
  ))
  testthat::expect_true("rel.Cfac.rotation_2021-2025" %in% names(res))
  testthat::expect_equal(nrow(res), 5L)
})


test_that("the input is still validated", {

  files <- example.files.parallel.style()

  # a single element is not a rotation
  testthat::expect_error(
    suppressMessages(fieldcoveR::compute.rotations.Cfactor(
      df.Cfactor = files[[1]], col.df.crops.type = "crop_code",
      save.result = FALSE, verbose = FALSE)),
    "at least two years"
  )
  # a path that does not exist
  testthat::expect_error(
    suppressMessages(fieldcoveR::compute.rotations.Cfactor(
      df.Cfactor = c(files[[1]], "does_not_exist.csv"),
      col.df.crops.type = "crop_code", save.result = FALSE, verbose = FALSE)),
    "does not exist"
  )
})
