
# The management practice is a DECLARATION LIST: it names only the fields whose
# practice departs from the usual one. Not being named is therefore an answer -
# the field is farmed under 'management.default' - and not a gap. The practice
# is free text, so a study can describe as many categories as it needs. It is
# carried through the results as a descriptive attribute and never influences
# the C-factor itself.


test_that("get.fields.management() accepts the ways of declaring the practice", {

  expected <- c("TCC000002" = "organic", "TCC000005" = "soil conservation")

  # as a named vector
  testthat::expect_equal(get.fields.management(expected, verbose = FALSE), expected)

  # as a data.frame, naming the two columns
  as.table <- data.frame(
    field.id   = c("TCC000002", "TCC000005"),
    management = c("organic", "soil conservation"),
    stringsAsFactors = FALSE
  )
  testthat::expect_equal(get.fields.management(as.table, verbose = FALSE), expected)

  # as a CSV file path, with columns of another name
  f <- file.path(tempdir(), "fieldcoveR-management.csv")
  utils::write.csv(
    data.frame(fid = names(expected), practice = unname(expected)),
    f, row.names = FALSE
  )
  testthat::expect_equal(
    get.fields.management(f, col.management.id = "fid", col.management = "practice", verbose = FALSE),
    expected
  )
  file.remove(f)

  # nothing declared
  testthat::expect_length(get.fields.management(NULL, verbose = FALSE), 0)

  # an unnamed vector cannot say which field each practice belongs to
  testthat::expect_error(
    get.fields.management(c("organic", "conventional"), verbose = FALSE),
    "must be named"
  )
  # a field cannot be farmed two ways at once
  testthat::expect_error(
    get.fields.management(
      data.frame(field.id = c("A", "A"), management = c("organic", "conventional")),
      verbose = FALSE
    ),
    "declared more than once"
  )
  testthat::expect_error(
    get.fields.management(as.table, col.management = "absent", verbose = FALSE),
    "was not found"
  )
})


test_that("add.management.status() gives the unlisted fields the default", {

  rotations <- data.frame(
    field.id           = c("A", "B", "C"),
    rotation.crop_name = c("wheat > barley", "maize > wheat", "pea > wheat"),
    stringsAsFactors   = FALSE
  )

  res <- add.management.status(
    rotations,
    fields.management = c("A" = "organic", "C" = "minimum tillage"),
    verbose           = FALSE
  )

  # the declared ones keep their practice, the silent one falls back
  testthat::expect_equal(res$management, c("organic", "conventional", "minimum tillage"))
  testthat::expect_type(res$management, "character")

  # the default is configurable
  res.other <- add.management.status(
    rotations, fields.management = c("A" = "organic"),
    management.default = "unknown", verbose = FALSE
  )
  testthat::expect_equal(res.other$management[[2]], "unknown")

  # sits next to the succession it describes, not at the far right
  testthat::expect_equal(which(names(res) == "management"), 3L)

  # nothing to go on: the table is returned untouched
  testthat::expect_identical(add.management.status(rotations, verbose = FALSE), rotations)

  # an existing column wins over everything else
  already <- rotations
  already$management <- c("organic", "organic", "organic")
  testthat::expect_equal(
    add.management.status(already, fields.management = c("A" = "conventional"),
                          verbose = FALSE)$management,
    rep("organic", 3)
  )
})


test_that("add.management.status() reduces a change of practice year by year", {

  # 'A' converts part-way through the window, 'B' never changes
  rotations <- data.frame(
    field.id            = c("A", "B"),
    rotation.crop_name  = c("wheat > barley > wheat", "maize > wheat > maize"),
    rotation.management = c("conventional > conventional > organic",
                            "organic > organic > organic"),
    stringsAsFactors    = FALSE
  )

  last  <- add.management.status(rotations, management.rule = "last",  verbose = FALSE)
  first <- add.management.status(rotations, management.rule = "first", verbose = FALSE)
  most  <- add.management.status(rotations, management.rule = "most",  verbose = FALSE)

  testthat::expect_equal(last$management,  c("organic", "organic"))
  testthat::expect_equal(first$management, c("conventional", "organic"))
  testthat::expect_equal(most$management,  c("conventional", "organic"))

  # the succession itself is left untouched, so another rule can be applied
  testthat::expect_equal(last$rotation.management, rotations$rotation.management)

  # the succession is preferred over a declaration list
  testthat::expect_equal(
    add.management.status(rotations, fields.management = c("A" = "biodynamic"),
                          management.rule = "last", verbose = FALSE)$management,
    c("organic", "organic")
  )
})


test_that("the practice is carried from the crop table to one row per field", {

  crops <- data.frame(
    field.id     = c("F1", "F1", "F2"),
    year         = 2025L, year.focus = 2025L,
    period.focus = "harvest", resolution = "year",
    crop_code    = c("115", "210", "602"),
    crop_name    = c("Wheat", "Pea", "Potato"),
    management   = c("conventional", "conventional", "organic"),
    ref.Cfac.id  = c("a", "b", "c"),
    area_ha      = c(3, 1, 5),
    Cfac.year_2025   = c(0.12, 0.20, 0.29),
    Cfac.annual_2025 = c(0.12, 0.20, 0.29),
    stringsAsFactors = FALSE
  )

  rel <- relative.crop.Cfactor(
    crops, "year", c("crop_code", "crop_name"), "ref.Cfac.id", "area_ha",
    col.management = "management"
  )
  testthat::expect_true("management" %in% names(rel))
  testthat::expect_equal(rel$management[rel$field.id == "F2"], "organic")

  simp <- simplify.fields.Cfactor(
    rel, "year", c("crop_code", "crop_name"), "ref.Cfac.id", "area_ha",
    col.management = "management"
  )

  # a field-level attribute, so summarising the field's crops is exact
  testthat::expect_true("main.management" %in% names(simp))
  testthat::expect_equal(simp$main.management[simp$field.id == "F1"], "conventional")
  testthat::expect_equal(simp$main.management[simp$field.id == "F2"], "organic")

  # the dominant crop is still the largest one
  testthat::expect_equal(simp$main.crop_name[simp$field.id == "F1"], "Wheat")

  # left out entirely when not asked for
  simp.none <- simplify.fields.Cfactor(
    rel, "year", c("crop_code", "crop_name"), "ref.Cfac.id", "area_ha"
  )
  testthat::expect_false(any(grepl("management", names(simp.none))))
})


# --- the example area: TCC000001 soil conservation, TCC000002/3/5 organic,
#     TCC000004 conventional, constant across 2021-2025 ------------------------

example.long.term <- function(col.management = "management") {
  years <- 2021:2025
  suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor = lapply(years, function(y) {
      system.file("extdata", paste0("example_field_merged_", y, ".csv"), package = "fieldcoveR")
    }),
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    col.management    = col.management,
    digits.Cfac       = 3,
    save.result       = FALSE,
    verbose           = FALSE
  ))
}


test_that("compute.rotations.Cfactor() carries the practice through", {

  long.term <- example.long.term()
  row.names(long.term) <- long.term$field.id

  # picked up on its own: 'management' is never part of 'col.df.crops.type'
  testthat::expect_true("rotation.management" %in% names(long.term))

  # one entry per year, like the crop successions
  testthat::expect_equal(
    long.term["TCC000004", "rotation.management"],
    paste(rep("conventional", 5), collapse = " > ")
  )
  testthat::expect_equal(
    long.term["TCC000001", "rotation.management"],
    paste(rep("soil conservation", 5), collapse = " > ")
  )

  # switched off on request
  testthat::expect_false("rotation.management" %in% names(example.long.term(NULL)))
})


test_that("rotations.pattern() keeps the practice out of the cycle recognition", {

  # resolved from the succession the table already carries: no list needed
  res <- suppressMessages(rotations.pattern(example.long.term(), save.result = FALSE, verbose = FALSE))
  row.names(res) <- res$field.id

  testthat::expect_true("management" %in% names(res))
  testthat::expect_equal(res["TCC000001", "management"], "soil conservation")
  testthat::expect_equal(res["TCC000004", "management"], "conventional")

  # the three cycles of the example area are recognised as before: a change of
  # management is not a change of crop, and must not split a rotation
  testthat::expect_length(unique(res$pattern.rotation.crop_code), 3)
  testthat::expect_equal(
    res["TCC000001", "pattern.rotation.crop_code"],
    res["TCC000003", "pattern.rotation.crop_code"]
  )
  testthat::expect_false("pattern.rotation.management" %in% names(res))
})


test_that("rotations.statistics() splits a rotation by the practice", {

  long.term <- example.long.term()

  # untouched by default, whatever the table carries
  plain <- suppressMessages(rotations.statistics(long.term, save.result = FALSE, verbose = FALSE))
  testthat::expect_equal(nrow(plain), 3)
  testthat::expect_false("management" %in% names(plain))

  res <- suppressMessages(rotations.statistics(
    long.term, by.management = TRUE, save.result = FALSE, verbose = FALSE
  ))

  testthat::expect_true("management" %in% names(res))
  testthat::expect_type(res$management, "character")

  # every field and every hectare is still accounted for, exactly once
  testthat::expect_equal(sum(res$n.field), 5L)
  testthat::expect_equal(sum(res$surf.total), 2.26 + 3.78 + 1.73 + 5.09 + 4.21)
  testthat::expect_true(is.integer(res$n.field))

  # the two fields sharing '115 > 602 > 411' are farmed differently, so that
  # rotation splits in two
  shared <- res[res$pattern.rotation.crop_code == "115 > 602 > 411", ]
  testthat::expect_equal(nrow(shared), 2)
  testthat::expect_setequal(shared$management, c("organic", "conventional"))
  testthat::expect_equal(shared$surf.total[shared$management == "organic"], 3.78)

  # a property of the cycle, so unaffected by the split
  testthat::expect_true(all(shared$n.cycle == 3L))

  # the split also works without the cycle recognition
  raw <- suppressMessages(rotations.statistics(
    long.term, by.management = TRUE, detect.pattern = FALSE,
    save.result = FALSE, verbose = FALSE
  ))
  testthat::expect_true("management" %in% names(raw))
  testthat::expect_equal(nrow(raw), 5)
})


test_that("rotations.statistics() refuses to split on nothing", {

  bare <- data.frame(
    field.id           = c("A", "B"),
    rotation.crop_name = c("wheat > barley", "maize > wheat"),
    area_ha            = c(2, 3),
    stringsAsFactors   = FALSE
  )
  bare[["rel.Cfac.rotation_2021-2025"]] <- c(0.2, 0.3)

  testthat::expect_error(
    suppressMessages(rotations.statistics(bare, by.management = TRUE,
                                          save.result = FALSE, verbose = FALSE)),
    "no management practice could be established"
  )
})
