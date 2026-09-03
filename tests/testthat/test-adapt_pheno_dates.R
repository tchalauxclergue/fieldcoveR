# Test 'adapt.pheno.dates
test_that("adapt.pheno.dates()", {

  dt.ref.pheno.data <- data.frame(
    "Category" = c("Winter crop", "Spring crop", "Row crop", "Winter crop"),
    "Group"    = c("Small grain", "Small grain", "Field pea", "Small grain"),
    "Crop"     = c("Wheat",       "Spelt",       "Field pea", "Wheat 2"),
    "F"        = c("01-Oct",      "15-Oct",      "20-Oct",    "01/10"),
    "SB"       = c("09-Oct",      "05-Apr",      "01-Apr",    "09/10"),
    "P10pct"   = c("15-Nov",      "29-Apr",      "01-May",    "15/11"),
    "P50pct"   = c("20-Mar",      "09-May",      "01-Jun",    "20/03"),
    "P75pct"   = c("08-Apr",      "14-May",      "n.r.",      "08/04"),
    "H"        = c("04-Aug",      "21-Aug",      "01-Aug",    "04/08")
  )

  year <- 2025

  pheno.columns <- c("Category", "Group", "Crop")

  pheno.values.1 <- c("Winter crop", "Small grain", "Wheat") # winter crop
  pheno.values.2 <- c("Spring crop", "Small grain", "Spelt") # spring crop
  pheno.values.3 <- c("Row crop", "Field pea", "Field pea") # test skip.format
  pheno.values.4 <- c("Winter crop", "Small grain", "Wheat 2") # change date format
  pheno.values.5 <- c("Winter crop", "Small grain", "Wheat 3") # error in dates

  # winter crop
  new.start.date.1 <- "05-Oct"
  new.end.date.1 <- "26-Jul"
  # spring crop
  new.start.date.2 <- "05-Oct"
  new.end.date.2 <- "30-Aug"
  # spring crop
  new.start.date.4 <- "05/10"
  new.end.date.4 <- "30/08"

  stage.start <- "SB"
  stage.end <- "H"

  date.format.1 <- "%d-%b"
  date.format.4 <- "%d/%m"

  all.stages <- c("F", "SB", "P10pct", "P50pct", "P75pct", "H")
  crop.stages <- c("SB", "P10pct", "P50pct", "P75pct", "H")
  prep.stages <- c("F")
  skip.format <- "n.r."
  final.stage.duration <- 1L
  digits.rel.dur <- 4

  # Expected results
  resu.labels <- c("Category", "Group", "Crop", "Cultiv.year", "Date.new_SB", "Date.new_H", "Cultiv.dur.obs_days", "is.overwintering", "Date.ref_F", "Date.ref_SB",
                   "Date.ref_P10pct", "Date.ref_P50pct", "Date.ref_P75pct", "Date.ref_H", "Rel.dur_F", "Rel.dur_SB", "Rel.dur_P10pct", "Rel.dur_P50pct",
                   "Rel.dur_P75pct", "Rel.dur_H", "Dur.obs_F_days", "Dur.obs_SB_days", "Dur.obs_P10pct_days", "Dur.obs_P50pct_days", "Dur.obs_P75pct_days",
                   "Dur.obs_H_days", "Date.obs_F", "Date.obs_SB", "Date.obs_P10pct", "Date.obs_P50pct", "Date.obs_P75pct", "Date.obs_H")

  expected.resu.1 <- c("Winter crop", "Small grain", "Wheat", "2025", "2024-10-05", "2025-07-26", "295", "TRUE", "01-Oct", "09-Oct", "15-Nov",
                       "20-Mar", "08-Apr", "04-Aug", "0.0266", "0.1229", "0.4186", "0.0631", "0.392", "0", "7", "36", "123", "19", "116", "1",
                       "2024-09-28", "2024-10-05", "2024-11-09", "2025-03-12", "2025-04-01", "2025-07-26")
  names(expected.resu.1) <- resu.labels

  expected.resu.2 <- c("Spring crop", "Small grain", "Spelt", "2025", "2024-10-05", "2025-08-30", "330", "TRUE", "15-Oct", "05-Apr", "29-Apr",
                       "09-May", "14-May", "21-Aug", "1.2446", "0.1727", "0.0719", "0.036", "0.7122", "0", "410", "57", "24", "12", "236", "1",
                       "2023-08-22", "2024-10-05", "2024-11-30", "2024-12-24", "2025-01-05", "2025-08-30")
  names(expected.resu.2) <- resu.labels

  expected.resu.3 <- c("Row crop", "Field pea", "Field pea", "2025", "2024-10-05", "2025-08-30", "330", "TRUE", "20-Oct", "01-Apr", "01-May",
                       "01-Jun", "n.r.", "01-Aug", "1.3333", "0.2439", "0.252", "0.4959", "0", "0", "439", "81", "84", "164", "0", "1",
                       "2023-07-24", "2024-10-05", "2024-12-24", "2025-03-18", NA, "2025-08-30")
  names(expected.resu.3) <- resu.labels

  expected.resu.4 <- c("Winter crop", "Small grain", "Wheat 2", "2025", "2024-10-05", "2025-08-30", "330", "TRUE", "01/10", "09/10", "15/11",
                       "20/03", "08/04", "04/08", "0.0266", "0.1229", "0.4186", "0.0631", "0.392", "0", "8", "41", "138", "21", "129", "1",
                       "2024-09-27", "2024-10-05", "2024-11-14", "2025-04-02", "2025-04-23", "2025-08-30" )
  names(expected.resu.4) <- resu.labels

  ## TESTS ##
  # Winter crop
  expect_equal(
    object = fieldcoveR::adapt.pheno.dates(
      ref.pheno.data       = dt.ref.pheno.data,
      pheno.columns        = pheno.columns,
      pheno.values         = pheno.values.1,
      new.stage.start.date = new.start.date.1,
      new.stage.end.date   = new.end.date.1,
      stage.start          = stage.start,
      stage.end            = stage.end,
      year                 = year,
      date.format          = date.format.1,
      all.stages           = all.stages,
      crop.stages          = crop.stages,
      prep.stages          = prep.stages,
      skip.format          = skip.format,
      final.stage.duration = final.stage.duration,
      digits.rel.dur       = digits.rel.dur
    ),
    expected = expected.resu.1
  )

  # Spring crop
  expect_equal(
    object = fieldcoveR::adapt.pheno.dates(
      ref.pheno.data       = dt.ref.pheno.data,
      pheno.columns        = pheno.columns,
      pheno.values         = pheno.values.2,
      new.stage.start.date = new.start.date.2,
      new.stage.end.date   = new.end.date.2,
      stage.start          = stage.start,
      stage.end            = stage.end,
      year                 = year,
      date.format          = date.format.1,
      all.stages           = all.stages,
      crop.stages          = crop.stages,
      prep.stages          = prep.stages,
      skip.format          = skip.format,
      final.stage.duration = final.stage.duration,
      digits.rel.dur       = digits.rel.dur
    ),
    expected = expected.resu.2
  )

  # test skip.format
  expect_equal(
    object = fieldcoveR::adapt.pheno.dates(
      ref.pheno.data       = dt.ref.pheno.data,
      pheno.columns        = pheno.columns,
      pheno.values         = pheno.values.3,
      new.stage.start.date = new.start.date.2,
      new.stage.end.date   = new.end.date.2,
      stage.start          = stage.start,
      stage.end            = stage.end,
      year                 = year,
      date.format          = date.format.1,
      all.stages           = all.stages,
      crop.stages          = crop.stages,
      prep.stages          = prep.stages,
      skip.format          = skip.format,
      final.stage.duration = final.stage.duration,
      digits.rel.dur       = digits.rel.dur
    ),
    expected = expected.resu.3
  )

    # test other date format
    expect_equal(
      object = fieldcoveR::adapt.pheno.dates(
        ref.pheno.data       = dt.ref.pheno.data,
        pheno.columns        = pheno.columns,
        pheno.values         = pheno.values.4,
        new.stage.start.date = new.start.date.4,
        new.stage.end.date   = new.end.date.4,
        stage.start          = stage.start,
        stage.end            = stage.end,
        year                 = year,
        date.format          = date.format.4,
        all.stages           = all.stages,
        crop.stages          = crop.stages,
        prep.stages          = prep.stages,
        skip.format          = skip.format,
        final.stage.duration = final.stage.duration,
        digits.rel.dur       = digits.rel.dur
      ),
      expected = expected.resu.4
  )
})
