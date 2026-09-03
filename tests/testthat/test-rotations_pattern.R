
# 'rotations.pattern()' reduces a crop succession to the shortest cycle it
# repeats, written in a canonical form, so that two fields following the same
# rotation from a different starting year end up with the same label.

make.rotations <- function(...) {
  data.frame(..., stringsAsFactors = FALSE, check.names = FALSE)
}


test_that("rotations.pattern() recognises one cycle seen from different years", {

  rotations <- make.rotations(
    field.id           = c("A", "B", "C"),
    rotation.crop_name = c(
      "wheat > barley > potato > wheat > barley",  # the cycle,
      "barley > potato > wheat > barley > potato", # seen one year later,
      "barley > wheat > potato > barley > wheat"   # the same crops, another order
    )
  )

  res <- rotations.pattern(rotations, save.result = FALSE, verbose = FALSE)

  # A and B are the same rotation, C is not
  testthat::expect_equal(res$pattern.rotation.crop_name[[1]], res$pattern.rotation.crop_name[[2]])
  testthat::expect_false(res$pattern.rotation.crop_name[[1]] == res$pattern.rotation.crop_name[[3]])

  # the canonical form starts on the alphabetically first crop of the cycle
  testthat::expect_equal(res$pattern.rotation.crop_name[[1]], "barley > potato > wheat")
  testthat::expect_equal(res$pattern.rotation.crop_name[[3]], "barley > wheat > potato")

  # three-year cycle, seen 5/3 of a time over the window
  testthat::expect_equal(res$n.cycle, c(3L, 3L, 3L))
  testthat::expect_equal(res$n.repeat, rep(round(5 / 3, 2), 3))

  # the original successions are kept untouched
  testthat::expect_equal(res$rotation.crop_name, rotations$rotation.crop_name)
})


test_that("rotations.pattern() gives every phase of a cycle the same label", {

  # all three writings of the same cycle must collapse onto one pattern
  rotations <- make.rotations(
    field.id           = c("A", "B", "C"),
    rotation.crop_name = c(
      "maize > wheat > barley",
      "wheat > barley > maize",
      "barley > maize > wheat"
    )
  )

  res <- rotations.pattern(rotations, save.result = FALSE, verbose = FALSE)

  testthat::expect_length(unique(res$pattern.rotation.crop_name), 1)
  testthat::expect_equal(unique(res$pattern.rotation.crop_name), "barley > maize > wheat")

  # no repetition observed: the window covers the cycle exactly once
  testthat::expect_equal(res$n.cycle, c(3L, 3L, 3L))
  testthat::expect_equal(res$n.repeat, c(1, 1, 1))
})


test_that("rotations.pattern() drives the detection with 'col.reference'", {

  # The crop was renamed between two years - "Silage maize" then "Silage maize
  # (as the main feed)" - although its code did not change. Read on the names,
  # the succession no longer repeats; read on the codes, it does. The shift
  # found on the reference column is then applied to the other ones, so that
  # codes and names always describe the same phase of the cycle.
  rotations <- make.rotations(
    field.id           = "A",
    rotation.crop_code = "602 > 411 > 115 > 602 > 411",
    rotation.crop_name = "Potatoes > Silage maize > Winter wheat > Potatoes > Silage maize (as the main feed)"
  )

  on.codes <- rotations.pattern(rotations, col.reference = "rotation.crop_code",
                                save.result = FALSE, verbose = FALSE)
  on.names <- rotations.pattern(rotations, col.reference = "rotation.crop_name",
                                save.result = FALSE, verbose = FALSE)

  # the codes repeat every three years ...
  testthat::expect_equal(on.codes$n.cycle, 3L)
  testthat::expect_equal(on.codes$pattern.rotation.crop_code, "115 > 602 > 411")
  # ... and the names follow the very same shift
  testthat::expect_equal(on.codes$pattern.rotation.crop_name, "Winter wheat > Potatoes > Silage maize")

  # read on the inconsistent names, no repetition can be found
  testthat::expect_equal(on.names$n.cycle, 5L)

  # 'col.reference' defaults to the first succession column
  testthat::expect_equal(
    rotations.pattern(rotations, save.result = FALSE, verbose = FALSE)$pattern.rotation.crop_code,
    on.codes$pattern.rotation.crop_code
  )
})


test_that("rotations.pattern() handles cycles that do not divide the window", {

  rotations <- make.rotations(
    field.id           = c("A", "B"),
    rotation.crop_name = c(
      "wheat > barley > wheat > barley",          # two-year cycle, seen twice
      "wheat > barley > maize > pea > wheat"      # four-year cycle, seen once and a bit
    )
  )

  res <- rotations.pattern(rotations, save.result = FALSE, verbose = FALSE)

  testthat::expect_equal(res$n.cycle, c(2L, 4L))
  testthat::expect_equal(res$n.repeat, c(2, round(5 / 4, 2)))
  testthat::expect_equal(res$pattern.rotation.crop_name[[1]], "barley > wheat")
})


test_that("rotations.pattern() saves only when asked to", {

  save.dir <- file.path(tempdir(), "fieldcoveR-pattern-save")
  dir.create(save.dir, showWarnings = FALSE, recursive = TRUE)

  rotations <- make.rotations(
    field.id           = "A",
    rotation.crop_name = "wheat > barley > wheat"
  )

  expected.file <- file.path(save.dir, "Cfactor_rotations-pattern_test.csv")
  if (file.exists(expected.file)) file.remove(expected.file)

  rotations.pattern(rotations, save.result = FALSE, save.dir = save.dir,
                    note = "test", verbose = FALSE)
  testthat::expect_false(file.exists(expected.file))

  rotations.pattern(rotations, save.result = TRUE, save.dir = save.dir,
                    note = "test", verbose = FALSE)
  testthat::expect_true(file.exists(expected.file))

  # 'return.result = FALSE' still saves, but returns nothing
  testthat::expect_null(
    rotations.pattern(rotations, save.result = TRUE, save.dir = save.dir,
                      note = "test", return.result = FALSE, verbose = FALSE)
  )

  file.remove(expected.file)
})


test_that("rotations.pattern() validates its arguments", {

  rotations <- make.rotations(
    field.id           = "A",
    rotation.crop_name = "wheat > barley"
  )

  # nothing to group on
  testthat::expect_error(
    rotations.pattern(make.rotations(field.id = "A", crops = "wheat"), save.result = FALSE),
    "No crop succession column"
  )
  # a column that does not exist
  testthat::expect_error(
    rotations.pattern(rotations, col.rotation = "rotation.absent", save.result = FALSE),
    "not found in"
  )
  # a reference outside of 'col.rotation'
  testthat::expect_error(
    rotations.pattern(rotations, col.reference = "field.id", save.result = FALSE),
    "must be one of"
  )
  # empty and wrongly typed input
  testthat::expect_error(rotations.pattern(rotations[0, ], save.result = FALSE), "is empty")
  testthat::expect_error(rotations.pattern(42, save.result = FALSE), "file path")
})


test_that("rotations.pattern() recognises the rotations of the example area", {

  years <- 2021:2025

  df.Cfactor <- lapply(years, function(y) {
    system.file("extdata", paste0("example_field_merged_", y, ".csv"), package = "fieldcoveR")
  })

  long.term <- suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor        = df.Cfactor,
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    digits.Cfac       = 3,
    save.result       = FALSE,
    verbose           = FALSE
  ))

  res <- as.data.frame(rotations.pattern(long.term, save.result = FALSE, verbose = FALSE))
  row.names(res) <- res$field.id

  # TCC000001 and TCC000003 run the same three-year cycle, one phase apart;
  # so do TCC000002 and TCC000004. TCC000005 follows a four-year one.
  testthat::expect_equal(
    res["TCC000001", "pattern.rotation.crop_code"],
    res["TCC000003", "pattern.rotation.crop_code"]
  )
  testthat::expect_equal(
    res["TCC000002", "pattern.rotation.crop_code"],
    res["TCC000004", "pattern.rotation.crop_code"]
  )
  testthat::expect_length(unique(res$pattern.rotation.crop_code), 3)

  # the raw successions are all different: without the recognition, the five
  # fields would count as five rotations
  testthat::expect_length(unique(res$rotation.crop_code), 5)

  testthat::expect_equal(
    res[c("TCC000001", "TCC000002", "TCC000003", "TCC000004", "TCC000005"), "n.cycle"],
    c(3L, 3L, 3L, 3L, 4L)
  )

  # 'Silage maize' was renamed between 2022 and 2025 on TCC000002: reading the
  # codes (the reference column) is what keeps its cycle detectable
  testthat::expect_equal(res["TCC000002", "pattern.rotation.crop_code"], "115 > 602 > 411")
  testthat::expect_equal(res["TCC000002", "pattern.rotation.crop_name"],
                         "Winter wheat > Potatoes > Silage maize")
})


test_that("rotations.pattern() handles unrecorded years via 'incomplete'", {

  # Fields recorded for only part of the window, plus one with interior gaps.
  # D and E follow the same three-year cycle, E only recorded from year 5.
  rotations <- make.rotations(
    field.id = c("A", "B", "C", "D", "E", "F"),
    rotation.crop_code = c(
      "451 > NA > NA > NA",              # one year, then dropped
      "451 > NA > NA > NA",              # same
      "131 > 131 > 411 > 115 > NA > NA", # four years, then dropped
      "115 > 131 > 210 > 115 > 131 > 210",
      "NA > NA > 115 > 131 > 210 > 115",  # enters late, same cycle as D, 4 years seen
      "115 > NA > 131 > 210"             # an interior gap
    )
  )

  # keep (default): NA is a crop, so every drop-out is its own long cycle
  keep <- rotations.pattern(rotations, save.result = FALSE, verbose = FALSE)
  testthat::expect_equal(keep$n.cycle[keep$field.id == "A"], 4L)
  testthat::expect_false(
    keep$pattern.rotation.crop_code[keep$field.id == "D"] ==
    keep$pattern.rotation.crop_code[keep$field.id == "E"]
  )

  # trim: leading/trailing NA dropped; E now groups with D, the interior gap
  # of F is preserved
  trim <- rotations.pattern(rotations, incomplete = "trim", save.result = FALSE, verbose = FALSE)
  row.names(trim) <- trim$field.id
  testthat::expect_equal(trim["A", "pattern.rotation.crop_code"], "451")
  testthat::expect_equal(trim["A", "n.cycle"], 1L)
  testthat::expect_equal(trim["A", "pattern.rotation.crop_code"],
                         trim["B", "pattern.rotation.crop_code"])
  testthat::expect_equal(trim["D", "pattern.rotation.crop_code"],
                         trim["E", "pattern.rotation.crop_code"])
  testthat::expect_true(grepl("NA", trim["F", "pattern.rotation.crop_code"]))

  # n.repeat is computed on the years that remain: E saw the 3-cycle 4/3 times
  testthat::expect_equal(trim["E", "n.repeat"], round(4 / 3, 2))

  # drop: interior gaps close too, so F collapses onto the same cycle as D
  drop <- rotations.pattern(rotations, incomplete = "drop", save.result = FALSE, verbose = FALSE)
  row.names(drop) <- drop$field.id
  testthat::expect_false(grepl("NA", drop["F", "pattern.rotation.crop_code"]))
  testthat::expect_equal(drop["F", "pattern.rotation.crop_code"],
                         drop["D", "pattern.rotation.crop_code"])
})


test_that("rotations.pattern() trims across every succession column together", {

  # a dropped year is missing in both the code and the name; trimming must keep
  # the two columns aligned so they still describe the same phase
  rotations <- make.rotations(
    field.id = "A",
    rotation.crop_code = "NA > 115 > 602 > 411 > NA",
    rotation.crop_name = "NA > Wheat > Potato > Maize > NA"
  )

  res <- rotations.pattern(rotations, incomplete = "trim", save.result = FALSE, verbose = FALSE)
  testthat::expect_equal(res$pattern.rotation.crop_code, "115 > 602 > 411")
  testthat::expect_equal(res$pattern.rotation.crop_name, "Wheat > Potato > Maize")
  testthat::expect_equal(res$n.cycle, 3L)
})


test_that("rotations.pattern() returns NA for a field with no recorded year", {

  rotations <- make.rotations(
    field.id = c("A", "B"),
    rotation.crop_code = c("NA > NA > NA", "115 > 131 > 210")
  )

  res <- rotations.pattern(rotations, incomplete = "trim", save.result = FALSE, verbose = FALSE)
  testthat::expect_true(is.na(res$pattern.rotation.crop_code[res$field.id == "A"]))
  testthat::expect_true(is.na(res$n.cycle[res$field.id == "A"]))
  testthat::expect_equal(res$pattern.rotation.crop_code[res$field.id == "B"], "115 > 131 > 210")
})


test_that("rotations.pattern() records the NA handling in the file name", {

  rotations <- make.rotations(
    field.id = "A",
    rotation.crop_code = "115 > 131 > NA"
  )

  dir <- file.path(tempdir(), "fieldcoveR-pattern-incomplete-name")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  unlink(list.files(dir, full.names = TRUE))

  rotations.pattern(rotations, save.dir = dir, save.result = TRUE, verbose = FALSE)
  testthat::expect_true(file.exists(file.path(dir, "Cfactor_rotations-pattern.csv")))

  rotations.pattern(rotations, incomplete = "trim", save.dir = dir,
                    save.result = TRUE, verbose = FALSE)
  testthat::expect_true(file.exists(file.path(dir, "Cfactor_rotations-pattern_trim.csv")))

  rotations.pattern(rotations, incomplete = "drop", note = "Glonn", save.dir = dir,
                    save.result = TRUE, verbose = FALSE)
  testthat::expect_true(file.exists(file.path(dir, "Cfactor_rotations-pattern_drop_Glonn.csv")))

  unlink(dir, recursive = TRUE)
})
