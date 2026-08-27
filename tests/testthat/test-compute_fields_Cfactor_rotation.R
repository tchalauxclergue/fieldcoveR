
test_that("compute.fields.Cfactor.rotation()", {

  year       <- 2025
  resolution <- "month"

  # ----- Inputs -----

  # The rotation takes the field polygons and crop records of BOTH years, as
  # lists named after the year they describe: 'year' feeds the harvest run,
  # 'year + 1' feeds the preparation run.
  v.fields <- list(
    "2025" = test_path("data", "test_parcels_2025.gpkg"),
    "2026" = test_path("data", "test_parcels_2026.gpkg")
  )
  df.fields.crops <- list(
    "2025" = test_path("data", "test_crop_2025.csv"),
    "2026" = test_path("data", "test_crop_2026.csv")
  )

  df.dictionary <- test_path("data", "test_dictionary.csv")
  ref.Cfactor   <- test_path("data", "test_ref_Cfactor.csv")

  ref.pheno.data     <- system.file("extdata", "Auerswald2021STR_PhenologicalStageDate_Germany_adapted.csv", package = "fieldcoveR")
  ref.new.pheno.data <- system.file("extdata", "JKI_CropCode.csv", package = "fieldcoveR")
  ref.SLR.data       <- system.file("extdata", "Auerswald2021STR_Crop_SoilLossRatio.csv", package = "fieldcoveR")

  path.to.new.pheno   <- test_path("data", "phenology")
  path.erosivity.data <- test_path("data", "erosivity")

  save.dir <- file.path(tempdir(), "fieldcoveR-test-cache")
  dir.create(save.dir, showWarnings = FALSE, recursive = TRUE)


  # ----- Helpers (same as test-compute_fields_Cfactor.R) -----

  read.expected <- function(file, all.character = FALSE) {
    utils::read.csv(
      test_path("data/saved_results", file),
      check.names = FALSE,
      colClasses  = if (all.character) "character" else NA
    )
  }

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


  # ----- Run the rotation -----

  suppressMessages(suppressWarnings(
    results <- fieldcoveR::compute.fields.Cfactor.rotation(
      year                  = year,
      resolution            = resolution,
      # Polygons information
      v.fields              = v.fields,
      col.v.fields.id       = "fid_",
      # Crop information
      df.fields.crops       = df.fields.crops,
      col.df.crops.id       = "fid",
      col.df.crops.type     = c("crop_code", "crop_name"),
      col.df.crops.surf     = "area_ha",
      # Periods merging
      transition.val        = 0,
      digits.Cfac           = 3,
      # Passed on to both compute.fields.Cfactor() runs
      df.dictionary         = df.dictionary,
      col.dictionary        = c("crop_code", "crop_name"),
      ref.pheno.data        = ref.pheno.data,
      col.ref.pheno         = c("Category", "Group", "Crop"),
      pheno.date.format     = "%d-%b",
      ref.Cfactor           = ref.Cfactor,
      col.ref.Cfactor       = "crop_name",
      col.ref.Cfactor.val   = "Cfactor",
      path.to.new.pheno     = path.to.new.pheno,
      new.pheno.stage.codes = c("preparation" = 10, "harvest" = 24),
      ref.new.pheno.data    = ref.new.pheno.data,
      col.new.pheno         = c("Category", "Group", "Crop"),
      col.new.pheno.val     = "Code",
      ref.SLR.data          = ref.SLR.data,
      col.SLR               = c("Cultivation_group", "Cultivation_type", "Previous_crop"),
      path.erosivity.data   = path.erosivity.data,
      resolution.erosivity  = "month",
      use.expected.cols     = TRUE,
      # Output
      save.dir              = save.dir,
      note                  = "test",
      save.result           = FALSE,
      save.intermediate     = FALSE,
      return.result         = TRUE,
      verbose               = FALSE,
      verbose.detailed      = FALSE
    )
  ))


  # ----- Test 1: returned structure -----

  testthat::expect_type(results, "list")
  testthat::expect_named(results, c("field.simplified", "harvest", "preparation"))


  # ----- Test 2: the harvest run reproduces the reference harvest results -----

  # The harvest run is 'compute.fields.Cfactor(period.focus = "harvest")' on
  # the 'year' declarations, so it must match the reference files exactly.
  expect_table_equal(
    results$harvest$crops,
    read.expected("Cfactor_2025_harvest_test_crops.csv", all.character = TRUE),
    "rotation / harvest / crops"
  )
  expect_table_equal(
    results$harvest$crops.relative,
    read.expected("Cfactor_2025_harvest_test_crops-surf-rel.csv"),
    "rotation / harvest / crops.relative"
  )
  expect_table_equal(
    results$harvest$field.simplified,
    read.expected("Cfactor_2025_harvest_test_fields.csv"),
    "rotation / harvest / field.simplified"
  )


  # ----- Test 3: each run is anchored to the right year and period -----

  harvest.simp     <- as.data.frame(results$harvest$field.simplified)
  preparation.simp <- as.data.frame(results$preparation$field.simplified)

  testthat::expect_true(all(harvest.simp$period.focus == "harvest"))
  testthat::expect_true(all(preparation.simp$period.focus == "preparation"))

  # 'compute.fields.Cfactor()' shifts the calendar internally, so the
  # preparation run describes the crop harvested in 'year + 1' while still
  # being anchored to 'year'.
  testthat::expect_equal(unique(as.character(harvest.simp$year)),           as.character(year))
  testthat::expect_equal(unique(as.character(harvest.simp$year.focus)),     as.character(year))
  testthat::expect_equal(unique(as.character(preparation.simp$year)),       as.character(year + 1L))
  testthat::expect_equal(unique(as.character(preparation.simp$year.focus)), as.character(year))


  # ----- Test 4: the merged table -----

  merged <- as.data.frame(results$field.simplified)

  # One row per field, and the same fields as the individual runs
  testthat::expect_equal(anyDuplicated(merged$field.id), 0L)
  testthat::expect_setequal(merged$field.id, harvest.simp$field.id)

  # The merge keeps the structure of a '$field.simplified' table, plus the
  # identity of the following crop taken from the preparation run.
  cols.following <- grep("^main\\.following\\.", names(merged), value = TRUE)
  cols.main      <- grep("^main\\.", names(harvest.simp), value = TRUE)

  testthat::expect_setequal(setdiff(names(merged), cols.following), names(harvest.simp))
  testthat::expect_setequal(cols.following, sub("^main\\.", "main.following.", cols.main))

  # 'main.*' describes the crop harvested during the year, 'main.following.*'
  # the one prepared at the end of it.
  for (nm in cols.main) {
    testthat::expect_equal(
      merged[[sub("^main\\.", "main.following.", nm)]],
      preparation.simp[match(merged$field.id, preparation.simp$field.id), ][[nm]],
      label = paste("merged /", nm)
    )
  }

  # C-factor values stay within their physical bounds
  cols.rel.cfac <- grep(paste0("^rel\\.Cfac\\.", resolution, "_"), names(merged), value = TRUE)
  col.annual    <- grep("^rel\\.Cfac\\.annual_", names(merged), value = TRUE)

  testthat::expect_length(cols.rel.cfac, 12)
  testthat::expect_length(col.annual, 1)

  merged.values <- unlist(merged[c(cols.rel.cfac, col.annual)])
  merged.values <- merged.values[!is.na(merged.values)]

  testthat::expect_true(all(is.finite(merged.values)))
  testthat::expect_true(all(merged.values >= 0 & merged.values <= 1))


  # ----- Test 5: the merge is exactly periods.merger() on the two runs -----

  expected.merged <- suppressMessages(suppressWarnings(
    fieldcoveR::periods.merger(
      df               = list(results$harvest$field.simplified,
                              results$preparation$field.simplified),
      field.id         = "field.id",
      col.values       = cols.rel.cfac,
      col.value.annual = col.annual,
      col.period.focus = "period.focus",
      periods          = c("harvest", "preparation"),
      transition.val   = 0,
      digits.Cfac      = 3,
      save.dir         = save.dir,
      note             = "test",
      year             = year,
      return.result    = TRUE
    )
  ))

  expect_table_equal(merged, expected.merged, "rotation / merged field.simplified")
})
