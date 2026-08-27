
test_that("compute.crop.Cfactor()", {

  year <- 2025

  ref.pheno.data <- data.frame(
    "Category" = c("Winter crop", "Spring crop", "Row crop",  "Winter crop"),
    "Group"    = c("Small grain", "Small grain", "Field pea", "Small grain"),
    "Crop"     = c("Wheat",       "Spelt",       "Field pea", "Wheat 2"),
    "F"        = c("01-Oct",      "15-Oct",      "20-Oct",    "01/10"),
    "SB"       = c("09-Oct",      "05-Apr",      "01-Apr",    "09/10"),
    "P10PrC"   = c("15-Nov",      "29-Apr",      "01-May",    "15/11"),
    "P50PrC"   = c("20-Mar",      "09-May",      "01-Jun",    "20/03"),
    "P75PrC"   = c("08-Apr",      "14-May",      "n.r.",      "08/04"),
    "H"        = c("04-Aug",      "21-Aug",      "01-Aug",    "04/08")
  )

  col.ref.pheno <- c("Category", "Group", "Crop")

  pheno.values.1 <- c("Winter crop", "Small grain", "Wheat")
  pheno.values.4 <- c("", "", "")

  # winter crop
  new.start.date.1 <- "05-Oct"
  new.end.date.1 <- "26-Jul"

  stage.start <- "SB"
  stage.end <- "H"

  date.format.1 <- "%d-%b"
  date.format.4 <- "%d/%m"

  # Reference annual Cfactor
  ref.Cfactor <- data.frame(
    "Crop_category" = c("Winter wheat", "Spring spelt", "Peas", "Cover-grass"),
    "Cfactor"       = c(0.12,  0.14, 0.2, 0.03)
  )
  col.ref.Cfactor <- "Crop_category"

  crop.Cfac.value.1 <- c("Winter wheat")
  names(crop.Cfac.value.1) <- col.ref.Cfactor

  crop.Cfac.value.4 <- c("Cover-grass")
  names(crop.Cfac.value.4) <- col.ref.Cfactor

  # Soil loss ratio
  ref.SLR.data <- data.frame(
    "Cultivation_group" = c("Small grain",  "Small grain",  "Field pea"),
    "Cultivation_type"  = c("conventional", "conventional", "conventional"),
    "Previous_crop"     = c("",             "root crops",   ""),
    "F"                 = c(32, 45, 32),
    "SB"                = c(46, 60, 65),
    "P10PrC"            = c(38, 42, 45),
    "P50PrC"            = c(3,  3,  5),
    "P75PrC"            = c(1,  1,  2),
    "H"                 = c(2,  3,  3)
  )

  SLR.cols.1 <- c("Cultivation_group", "Cultivation_type", "Previous_crop")

  SLR.values.1  <- c("Small grain", "conventional", "")
  SLR.values.4  <- c("", "", "")

  # Erosivity
  erosivity.values.1 <- stats::setNames(
    c(0, 0, 0, 0, 13, 15, 26, 6, 3, 15, 3, 12),
    nm = c("2025-01", "2025-02", "2025-03", "2025-04", "2025-05", "2025-06", "2025-07", "2025-08", "2025-09", "2025-10", "2025-11", "2025-12")
  )
  erosivity.values.2 <- stats::setNames(
    c(0, 1, 0, 0, 10, 36, 15, 1, 4, 12, 0, 8),
    nm = c("2024-01", "2024-02", "2024-03", "2024-04", "2024-05", "2024-06", "2024-07", "2024-08", "2024-09", "2024-10", "2024-11", "2024-12")
  )


  ## Expected results
  # result 1
  expected.resu.1  <- stats::setNames(
    c(
      "Winter crop", "Small grain", "Wheat", "2025", "2024-10-05", "2025-07-26", "295", "TRUE", "01-Oct", "09-Oct", "15-Nov", "20-Mar", "08-Apr", "04-Aug",
      "0.0266", "0.1229", "0.4186", "0.0631", "0.392", "0", "7", "36", "123", "19", "116", "1", "2024-09-28", "2024-10-05", "2024-11-09", "2025-03-12",
      "2025-04-01", "2025-07-26", "Winter wheat", "FALSE", "38", "38", "15", "1", "1", "1", "1", "2", "2", "2", "2", "2", "0", "0", "0", "0", "13",
      "15", "26", "6", "3", "15", "3", "12", "0", "0", "0", "0", "0.1398", "0.1613", "0.2796", "0.0645", "0.0323", "0.1613", "0.0323", "0.129", "0",
      "0", "0", "0", "0.001", "0.002", "0.003", "0.001", "0.001", "0.003", "0.001", "0.003", "0.015"
    ), nm = c(
      "Category", "Group", "Crop", "Cultiv.year", "Date.new_SB", "Date.new_H", "Cultiv.dur.obs_days", "is.overwintering", "Date.ref_F", "Date.ref_SB",
      "Date.ref_P10PrC", "Date.ref_P50PrC", "Date.ref_P75PrC", "Date.ref_H", "Rel.dur_F", "Rel.dur_SB", "Rel.dur_P10PrC", "Rel.dur_P50PrC",
      "Rel.dur_P75PrC", "Rel.dur_H", "Dur.obs_F_days", "Dur.obs_SB_days", "Dur.obs_P10PrC_days", "Dur.obs_P50PrC_days", "Dur.obs_P75PrC_days",
      "Dur.obs_H_days", "Date.obs_F", "Date.obs_SB", "Date.obs_P10PrC", "Date.obs_P50PrC", "Date.obs_P75PrC", "Date.obs_H", "Crop_category",
      "is.cover.crop", "SLR_2025-01", "SLR_2025-02", "SLR_2025-03", "SLR_2025-04", "SLR_2025-05", "SLR_2025-06", "SLR_2025-07", "SLR_2025-08", "SLR_2025-09",
      "SLR_2025-10", "SLR_2025-11", "SLR_2025-12", "Ero_2025-01", "Ero_2025-02", "Ero_2025-03", "Ero_2025-04", "Ero_2025-05", "Ero_2025-06", "Ero_2025-07",
      "Ero_2025-08", "Ero_2025-09", "Ero_2025-10", "Ero_2025-11", "Ero_2025-12", "REI_2025-01", "REI_2025-02", "REI_2025-03", "REI_2025-04", "REI_2025-05",
      "REI_2025-06", "REI_2025-07", "REI_2025-08", "REI_2025-09", "REI_2025-10", "REI_2025-11", "REI_2025-12", "Cfac.month_2025-01", "Cfac.month_2025-02",
      "Cfac.month_2025-03", "Cfac.month_2025-04", "Cfac.month_2025-05", "Cfac.month_2025-06", "Cfac.month_2025-07", "Cfac.month_2025-08",
      "Cfac.month_2025-09", "Cfac.month_2025-10", "Cfac.month_2025-11", "Cfac.month_2025-12", "Cfac.annual_2025"
    )
  )

  expected.resu.2  <- stats::setNames(
    c(
      "Winter crop", "Small grain", "Wheat", "2025", "2024-10-05", "2025-07-26", "295", "TRUE", "01-Oct", "09-Oct", "15-Nov", "20-Mar", "08-Apr", "04-Aug",
      "0.0266", "0.1229", "0.4186", "0.0631", "0.392", "0", "7", "36", "123", "19", "116", "1", "2024-09-28", "2024-10-05", "2024-11-09", "2025-03-12",
      "2025-04-01", "2025-07-26", "Winter wheat", "FALSE", "0", "0", "0", "0", "0", "0", "0", "0", "3", "44", "40", "38", "0", "1", "0", "0", "10",
      "36", "15", "1", "4", "12", "0", "8", "0", "0.0115", "0", "0", "0.1149", "0.4138", "0.1724", "0.0115", "0.046", "0.1379", "0", "0.092", "0",
      "0", "0", "0", "0", "0", "0", "0", "0.001", "0.061", "0", "0.035", "0.097"
    ), nm = c(
      "Category", "Group", "Crop", "Cultiv.year", "Date.new_SB", "Date.new_H", "Cultiv.dur.obs_days", "is.overwintering", "Date.ref_F", "Date.ref_SB",
      "Date.ref_P10PrC", "Date.ref_P50PrC", "Date.ref_P75PrC", "Date.ref_H", "Rel.dur_F", "Rel.dur_SB", "Rel.dur_P10PrC", "Rel.dur_P50PrC",
      "Rel.dur_P75PrC", "Rel.dur_H", "Dur.obs_F_days", "Dur.obs_SB_days", "Dur.obs_P10PrC_days", "Dur.obs_P50PrC_days", "Dur.obs_P75PrC_days",
      "Dur.obs_H_days", "Date.obs_F", "Date.obs_SB", "Date.obs_P10PrC", "Date.obs_P50PrC", "Date.obs_P75PrC", "Date.obs_H", "Crop_category",
      "is.cover.crop", "SLR_2024-01", "SLR_2024-02", "SLR_2024-03", "SLR_2024-04", "SLR_2024-05", "SLR_2024-06", "SLR_2024-07", "SLR_2024-08", "SLR_2024-09",
      "SLR_2024-10", "SLR_2024-11", "SLR_2024-12", "Ero_2024-01", "Ero_2024-02", "Ero_2024-03", "Ero_2024-04", "Ero_2024-05", "Ero_2024-06", "Ero_2024-07",
      "Ero_2024-08", "Ero_2024-09", "Ero_2024-10", "Ero_2024-11", "Ero_2024-12", "REI_2024-01", "REI_2024-02", "REI_2024-03", "REI_2024-04", "REI_2024-05",
      "REI_2024-06", "REI_2024-07", "REI_2024-08", "REI_2024-09", "REI_2024-10", "REI_2024-11", "REI_2024-12", "Cfac.month_2024-01", "Cfac.month_2024-02",
      "Cfac.month_2024-03", "Cfac.month_2024-04", "Cfac.month_2024-05", "Cfac.month_2024-06", "Cfac.month_2024-07", "Cfac.month_2024-08",
      "Cfac.month_2024-09", "Cfac.month_2024-10", "Cfac.month_2024-11", "Cfac.month_2024-12", "Cfac.annual_2024"
    )
  )

  expected.resu.3 <- stats::setNames(
    c(
      "Winter crop", "Small grain", "Wheat", "2025", "2024-10-05", "2025-07-26", "295", "TRUE", "01-Oct", "09-Oct", "15-Nov", "20-Mar", "08-Apr", "0.0267",
      "0.1233", "0.42", "0.0633", "0", "0.0033", "7", "37", "124", "19", "1", "0", "2024-09-28", "2024-10-05", "2024-11-10", "2025-03-14", "2025-04-03",
      "Winter wheat", "TRUE", "38", "38", "18", "1", "1", "1", "1", "1", "1", "1", "1", "1", "0", "0", "0", "0", "13", "15","26", "6", "3", "15", "3",
      "12", "0", "0", "0", "0", "0.1398", "0.1613", "0.2796", "0.0645", "0.0323", "0.1613", "0.0323", "0.129", "0", "0", "0", "0", "0.001", "0.002", "0.003",
      "0.001", "0", "0.002", "0", "0.001", "0.01"
    ), nm = c(
      "Category", "Group", "Crop", "Cultiv.year", "Date.new_SB", "Date.new_P75PrC", "Cultiv.dur.obs_days", "is.overwintering", "Date.ref_F", "Date.ref_SB",
      "Date.ref_P10PrC", "Date.ref_P50PrC", "Date.ref_P75PrC", "Rel.dur_F", "Rel.dur_SB", "Rel.dur_P10PrC", "Rel.dur_P50PrC", "Rel.dur_P75PrC",
      "Rel.dur_H", "Dur.obs_F_days", "Dur.obs_SB_days", "Dur.obs_P10PrC_days", "Dur.obs_P50PrC_days", "Dur.obs_P75PrC_days", "Dur.obs_H_days",
      "Date.obs_F", "Date.obs_SB", "Date.obs_P10PrC", "Date.obs_P50PrC", "Date.obs_P75PrC", "Crop_category", "is.cover.crop", "SLR_2025-01",
      "SLR_2025-02", "SLR_2025-03", "SLR_2025-04", "SLR_2025-05", "SLR_2025-06", "SLR_2025-07", "SLR_2025-08", "SLR_2025-09", "SLR_2025-10", "SLR_2025-11",
      "SLR_2025-12", "Ero_2025-01", "Ero_2025-02", "Ero_2025-03", "Ero_2025-04", "Ero_2025-05", "Ero_2025-06", "Ero_2025-07", "Ero_2025-08", "Ero_2025-09",
      "Ero_2025-10", "Ero_2025-11", "Ero_2025-12", "REI_2025-01", "REI_2025-02", "REI_2025-03", "REI_2025-04", "REI_2025-05", "REI_2025-06", "REI_2025-07",
      "REI_2025-08", "REI_2025-09", "REI_2025-10", "REI_2025-11", "REI_2025-12", "Cfac.month_2025-01", "Cfac.month_2025-02", "Cfac.month_2025-03",
      "Cfac.month_2025-04", "Cfac.month_2025-05", "Cfac.month_2025-06", "Cfac.month_2025-07", "Cfac.month_2025-08", "Cfac.month_2025-09",
      "Cfac.month_2025-10", "Cfac.month_2025-11", "Cfac.month_2025-12", "Cfac.annual_2025"
    )
  )

  expected.resu.4 <- stats::setNames(
    c(
      "Cover-grass", "TRUE", "0", "0", "0", "0", "13", "15", "26", "6", "3", "15", "3", "12", "0", "0", "0", "0", "0.1398", "0.1613", "0.2796",
      "0.0645", "0.0323", "0.1613", "0.0323", "0.129", "0.03"
    ), nm = c(
      "Crop_category", "is.cover.crop", "Ero_2025-01", "Ero_2025-02", "Ero_2025-03", "Ero_2025-04", "Ero_2025-05", "Ero_2025-06", "Ero_2025-07",
      "Ero_2025-08", "Ero_2025-09", "Ero_2025-10", "Ero_2025-11", "Ero_2025-12", "REI_2025-01", "REI_2025-02", "REI_2025-03", "REI_2025-04", "REI_2025-05",
      "REI_2025-06", "REI_2025-07", "REI_2025-08", "REI_2025-09", "REI_2025-10", "REI_2025-11", "REI_2025-12", "Cfac.annual_2025"
    )
  )



  ## TESTS ##
  # Winter crop compiled
  testthat::expect_equal(
    object = suppressMessages(fieldcoveR::compute.crop.Cfactor(
      year                 = year,
      ref.pheno.data       = ref.pheno.data,
      col.ref.pheno        = col.ref.pheno,
      pheno.values         = pheno.values.1,
      new.stage.start.date = new.start.date.1,
      new.stage.end.date   = new.end.date.1,
      period.focus         = "harvest",
      ref.Cfactor          = ref.Cfactor,
      col.ref.Cfactor      = col.ref.Cfactor,
      crop.Cfac.value      = crop.Cfac.value.1,
      ref.SLR.data         = ref.SLR.data,
      SLR.cols             = SLR.cols.1,
      SLR.values           = SLR.values.1,
      erosivity.values     = erosivity.values.1,
      resolution           = "month",
      digits.Cfac          = 3,
      is.cover.crop        = FALSE,
      verbose              = FALSE,
      return.format        = "compiled"
    )),
    expected = expected.resu.1
  )
  # Winter crop compiled
  testthat::expect_equal(
    object = suppressMessages(fieldcoveR::compute.crop.Cfactor(
      year                 = year,
      ref.pheno.data       = ref.pheno.data,
      col.ref.pheno        = col.ref.pheno,
      pheno.values         = pheno.values.1,
      new.stage.start.date = new.start.date.1,
      new.stage.end.date   = new.end.date.1,
      period.focus         = "preparation",
      ref.Cfactor          = ref.Cfactor,
      col.ref.Cfactor      = col.ref.Cfactor,
      crop.Cfac.value      = crop.Cfac.value.1,
      ref.SLR.data         = ref.SLR.data,
      SLR.cols             = SLR.cols.1,
      SLR.values           = SLR.values.1,
      erosivity.values     = erosivity.values.2,
      resolution           = "month",
      digits.Cfac          = 3,
      is.cover.crop        = FALSE,
      verbose              = FALSE,
      return.format        = "compiled"
    )),
    expected = expected.resu.2
  )
  # Winter crop compiled cover crop with phenology
  testthat::expect_equal(
    object = suppressMessages(fieldcoveR::compute.crop.Cfactor(
      year                 = year,
      ref.pheno.data       = ref.pheno.data,
      col.ref.pheno        = col.ref.pheno,
      pheno.values         = pheno.values.1,
      new.stage.start.date = new.start.date.1,
      new.stage.end.date   = new.end.date.1,
      period.focus         = "harvest",
      ref.Cfactor          = ref.Cfactor,
      col.ref.Cfactor      = col.ref.Cfactor,
      crop.Cfac.value      = crop.Cfac.value.1,
      ref.SLR.data         = ref.SLR.data,
      SLR.cols             = SLR.cols.1,
      SLR.values           = SLR.values.1,
      erosivity.values     = erosivity.values.1,
      resolution           = "month",
      digits.Cfac          = 3,
      is.cover.crop        = TRUE,
      verbose              = FALSE,
      return.format        = "compiled"
    )),
    expected = expected.resu.3
  )
  # No phenological data
  testthat::expect_equal(
    object = suppressMessages(fieldcoveR::compute.crop.Cfactor(
      year                 = year,
      ref.pheno.data       = ref.pheno.data,
      col.ref.pheno        = col.ref.pheno,
      pheno.values         = pheno.values.4,
      period.focus         = "harvest",
      ref.Cfactor          = ref.Cfactor,
      col.ref.Cfactor      = col.ref.Cfactor,
      crop.Cfac.value      = crop.Cfac.value.4,
      ref.SLR.data         = ref.SLR.data,
      SLR.cols             = SLR.cols.1,
      SLR.values           = SLR.values.4,
      erosivity.values     = erosivity.values.1,
      resolution           = "month",
      digits.Cfac          = 3,
      is.cover.crop        = TRUE,
      verbose              = FALSE,
      return.format        = "compiled"
    )),
    expected = expected.resu.4
  )
})
