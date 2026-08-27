
# 'relative.crop.Cfactor()' and 'simplify.fields.Cfactor()' are the two steps
# that turn per-crop C-factors into a surface-weighted, field-level value.
# They are tested here on a small hand-built table, so the arithmetic can be
# checked by hand:
#
#   field A: crop x on 1 ha + crop y on 3 ha  -> shares 0.25 / 0.75
#   field B: crop z on 2 ha                   -> share  1.00
#
# The crops are given smallest-surface-first on purpose: 'relative.crop.Cfactor()'
# re-orders each field from the largest crop to the smallest, so that
# 'simplify.fields.Cfactor()' can report the dominant one. The expected order
# is therefore y (3 ha), x (1 ha), z (2 ha) - and asserting it here is what
# pins that behaviour down.

make.crops <- function() {
  data.frame(
    field.id             = c("A", "A", "B"),
    year                 = "2025",
    year.focus           = "2025",
    period.focus         = "harvest",
    resolution           = "month",
    crop_code            = c("1", "2", "3"),
    crop_name            = c("x", "y", "z"),
    ref_name             = c("x", "y", "z"),
    area_ha              = c(1, 3, 2),
    `Cfac.month_2025-01` = c(0.4, 0.8, 0.5),
    `Cfac.month_2025-02` = c(0.2, 0.4, 0.1),
    `Cfac.annual_2025`   = c(0.6, 1.2, 0.6),
    check.names          = FALSE,
    stringsAsFactors     = FALSE
  )
}

relative.args <- list(
  resolution        = "month",
  col.df.crops.type = c("crop_code", "crop_name"),
  col.ref.Cfactor   = "ref_name",
  col.df.crops.surf = "area_ha"
)


test_that("relative.crop.Cfactor() weights each crop by its share of the field", {

  res <- as.data.frame(do.call(
    fieldcoveR::relative.crop.Cfactor,
    c(list(df.field.cultivation = make.crops()), relative.args)
  ))

  # ----- rows come back sorted by field, largest crop first -----
  testthat::expect_equal(res$field.id, c("A", "A", "B"))
  testthat::expect_equal(res$crop_name, c("y", "x", "z"))

  # ----- relative cultivated surface -----
  testthat::expect_true("rel.area_ha" %in% names(res))
  testthat::expect_equal(res$rel.area_ha, c(0.75, 0.25, 1))

  # ----- period-wise values are scaled by that share -----
  testthat::expect_equal(res[["rel.Cfac.month_2025-01"]], c(0.8 * 0.75, 0.4 * 0.25, 0.5 * 1))
  testthat::expect_equal(res[["rel.Cfac.month_2025-02"]], c(0.4 * 0.75, 0.2 * 0.25, 0.1 * 1))

  # ----- the annual value is the sum of the period-wise ones -----
  testthat::expect_equal(res[["rel.Cfac.annual_2025"]], c(0.90, 0.15, 0.60))
})


test_that("relative.crop.Cfactor() falls back to the annual value when there is no period breakdown", {

  # a crop with only a reference annual C-factor (e.g. grassland): no monthly
  # values, so the relative annual value is the annual one times the share.
  crops <- make.crops()
  crops[2, c("Cfac.month_2025-01", "Cfac.month_2025-02")] <- NA

  res <- as.data.frame(do.call(
    fieldcoveR::relative.crop.Cfactor,
    c(list(df.field.cultivation = crops), relative.args)
  ))

  # indexed by crop rather than by position, so the test does not depend on
  # the order the crops come back in
  testthat::expect_equal(res[["rel.Cfac.annual_2025"]][res$crop_name == "y"], 1.2 * 0.75)
})


test_that("simplify.fields.Cfactor() sums the crop contributions per field", {

  rel <- do.call(
    fieldcoveR::relative.crop.Cfactor,
    c(list(df.field.cultivation = make.crops()), relative.args)
  )

  simp <- as.data.frame(do.call(
    fieldcoveR::simplify.fields.Cfactor,
    c(list(df.field.cultivation.rel = rel), relative.args)
  ))

  # one row per field
  testthat::expect_equal(nrow(simp), 2)
  testthat::expect_equal(simp$field.id, c("A", "B"))

  # number of crops and total surface per field
  testthat::expect_equal(simp$n.crop, c(2L, 1L))
  testthat::expect_equal(simp$area_ha, c(4, 2))

  # the dominant crop of each field is reported, prefixed with 'main.':
  # 'y' covers 3 of the 4 ha of field A, 'z' is alone on field B
  testthat::expect_equal(simp$main.crop_name, c("y", "z"))
  testthat::expect_equal(simp$main.crop_code, c("2", "3"))

  # the field value is the sum of its crops' weighted values
  testthat::expect_equal(simp[["rel.Cfac.month_2025-01"]], c(0.1 + 0.6, 0.5))
  testthat::expect_equal(simp[["rel.Cfac.month_2025-02"]], c(0.05 + 0.3, 0.1))
  testthat::expect_equal(simp[["rel.Cfac.annual_2025"]],   c(0.15 + 0.90, 0.60))

  # no crop fell back on a reference annual C-factor here
  testthat::expect_false(any(simp$any.ref.Cfactor))
})


test_that("simplify.fields.Cfactor() returns NA for fields listed in 'missing.ids'", {

  rel <- do.call(
    fieldcoveR::relative.crop.Cfactor,
    c(list(df.field.cultivation = make.crops()), relative.args)
  )

  simp <- as.data.frame(do.call(
    fieldcoveR::simplify.fields.Cfactor,
    c(list(df.field.cultivation.rel = rel, missing.ids = "B"), relative.args)
  ))

  b <- simp[simp$field.id == "B", ]

  testthat::expect_true(is.na(b[["rel.Cfac.month_2025-01"]]))
  testthat::expect_true(is.na(b[["rel.Cfac.annual_2025"]]))

  # the other field is untouched
  a <- simp[simp$field.id == "A", ]
  testthat::expect_equal(a[["rel.Cfac.annual_2025"]], 1.05)
})
