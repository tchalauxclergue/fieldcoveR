
test_that("compute.fields.Cfactor()", {

  year       <- 2025
  resolution <- "month"

  # ----- Inputs -----

  v.fields.1        <- test_path("data", "test_parcels_2025.gpkg")
  df.fields.crops.1 <- test_path("data", "test_crop_2025.csv")
  df.dictionary     <- test_path("data", "test_dictionary.csv")
  ref.Cfactor       <- test_path("data", "test_ref_Cfactor.csv")

  ref.pheno.data     <- system.file("extdata", "Auerswald2021STR_PhenologicalStageDate_Germany_adapted.csv", package = "fieldcoveR")
  ref.new.pheno.data <- system.file("extdata", "JKI_CropCode.csv", package = "fieldcoveR")
  ref.SLR.data       <- system.file("extdata", "Auerswald2021STR_Crop_SoilLossRatio.csv", package = "fieldcoveR")

  path.to.new.pheno   <- test_path("data", "phenology")
  path.erosivity.data <- test_path("data", "erosivity")

  # when generating the test
  # save.dir <- test_path("data", "saved_results") ; save.result <- TRUE
  save.dir <- file.path(tempdir(), "fieldcoveR-test-cache")
  save.result <- FALSE

  dir.create(save.dir, showWarnings = FALSE, recursive = TRUE)


  # ----- Helpers -----

  # 'check.names = FALSE' keeps headers such as "rel.Cfac.month_2025-01"
  # intact - read.csv() would otherwise rename them to
  # "rel.Cfac.month_2025.01" and every comparison would fail on column names.
  read.expected <- function(file, all.character = FALSE) {
    utils::read.csv(
      test_path("data/saved_results", file),
      check.names = FALSE,
      colClasses  = if (all.character) "character" else NA
    )
  }

  # '$crops' is a fully character table, whereas '$crops.relative' and
  # '$field.simplified' carry real types - and read.csv() re-types everything
  # it reads (e.g. the quoted "2025" of 'year' comes back as an integer).
  # Compare column sets first, then align the expected column types on the
  # computed ones so that only the *values* are being tested.
  expect_table_equal <- function(computed, expected, label) {

    computed <- as.data.frame(computed)
    expected <- as.data.frame(expected)
    row.names(computed) <- NULL
    row.names(expected) <- NULL

    testthat::expect_setequal(names(computed), names(expected))

    # stop here when the column sets differ: the subsetting below would throw
    # 'undefined columns selected' and bury the expectation that just failed
    if (!setequal(names(computed), names(expected))) {
      return(invisible(NULL))
    }

    expected <- expected[names(computed)]

    for (nm in names(computed)) {
      expected[[nm]] <- switch(
        class(computed[[nm]])[1],
        "character" = as.character(expected[[nm]]),
        "numeric"   = as.numeric(expected[[nm]]),
        "integer"   = as.integer(expected[[nm]]),
        "logical"   = as.logical(expected[[nm]]),
        expected[[nm]]
      )
    }

    testthat::expect_equal(computed, expected, label = label)
  }


  # ----- Arguments shared by both runs -----

  cfactor.args <- list(
    year                  = year,
    resolution            = resolution,
    # Polygons information
    v.fields              = v.fields.1,
    col.v.fields.id       = "fid_",
    # Crop information
    df.fields.crops       = df.fields.crops.1,
    col.df.crops.id       = "fid",
    col.df.crops.type     = c("crop_code", "crop_name"),
    col.df.crops.surf     = "area_ha",
    # Dictionary
    df.dictionary         = df.dictionary,
    col.dictionary        = c("crop_code", "crop_name"),
    # Phenology
    ref.pheno.data        = ref.pheno.data,
    col.ref.pheno         = c("Category", "Group", "Crop"),
    pheno.date.format     = "%d-%b",
    # Reference C factor
    ref.Cfactor           = ref.Cfactor,
    col.ref.Cfactor       = "crop_name",
    col.ref.Cfactor.val   = "Cfactor",
    # New phenology
    path.to.new.pheno     = path.to.new.pheno,
    new.pheno.stage.codes = c("preparation" = 10, "harvest" = 24),
    ref.new.pheno.data    = ref.new.pheno.data,
    col.new.pheno         = c("Category", "Group", "Crop"),
    col.new.pheno.val     = "Code",
    # Soil loss ratio
    ref.SLR.data          = ref.SLR.data,
    col.SLR               = c("Cultivation_group", "Cultivation_type", "Previous_crop"),
    # Erosivity
    path.erosivity.data   = path.erosivity.data,
    resolution.erosivity  = "month",
    # Output
    digits.Cfac           = 3,
    save.dir              = save.dir,
    note                  = "test",
    save.result           = save.result,
    return.result         = TRUE,
    verbose               = FALSE,
    use.expected.cols     = TRUE
  )


  # ----- Test 1: harvest period -----

  suppressMessages(suppressWarnings(
    results.1 <- do.call(
      fieldcoveR::compute.fields.Cfactor,
      c(cfactor.args, list(period.focus = "harvest"))
    )
  ))

  expect_table_equal(
    results.1$crops,
    read.expected("Cfactor_2025_harvest_test_crops.csv", all.character = TRUE),
    "harvest / crops"
  )
  expect_table_equal(
    results.1$crops.relative,
    read.expected("Cfactor_2025_harvest_test_crops-surf-rel.csv"),
    "harvest / crops.relative"
  )
  expect_table_equal(
    results.1$field.simplified,
    read.expected("Cfactor_2025_harvest_test_fields.csv"),
    "harvest / field.simplified"
  )


  # ----- Test 2: preparation period -----

  suppressMessages(suppressWarnings(
    results.2 <- do.call(
      fieldcoveR::compute.fields.Cfactor,
      c(cfactor.args, list(period.focus = "preparation"))
    )
  ))

  expect_table_equal(
    results.2$crops,
    read.expected("Cfactor_2025_preparation_test_crops.csv", all.character = TRUE),
    "preparation / crops"
  )
  expect_table_equal(
    results.2$crops.relative,
    read.expected("Cfactor_2025_preparation_test_crops-surf-rel.csv"),
    "preparation / crops.relative"
  )
  expect_table_equal(
    results.2$field.simplified,
    read.expected("Cfactor_2025_preparation_test_fields.csv"),
    "preparation / field.simplified"
  )
})
