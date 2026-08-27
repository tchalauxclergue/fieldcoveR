
# 'rotations.statistics()' groups the field-level rotations by the cycle they
# follow and describes each one: how many fields, how much surface, and the
# distribution of the long-term C-factor.
#
# The hand-built table below is arranged so that every statistic can be
# checked by hand:
#
#   pattern P : A (2 ha, C = 0.10) and B (8 ha, C = 0.30)
#   pattern Q : C (5 ha, C = 0.20)

make.long.term <- function() {
  df <- data.frame(
    field.id           = c("A", "B", "C"),
    rotation.crop_name = c(
      "wheat > barley > potato > wheat > barley",  # pattern P
      "barley > potato > wheat > barley > potato", # pattern P, one year later
      "maize > wheat > maize > wheat > maize"      # pattern Q
    ),
    area_ha            = c(2, 8, 5),
    Cfac               = c(0.10, 0.30, 0.20),
    stringsAsFactors   = FALSE,
    check.names        = FALSE
  )
  names(df)[names(df) == "Cfac"] <- "rel.Cfac.rotation_2021-2025"
  return(df)
}


test_that("rotations.statistics() counts the fields and surfaces of each rotation", {

  res <- as.data.frame(rotations.statistics(
    df.rotations = make.long.term(),
    digits.Cfac  = 3,
    save.result  = FALSE,
    verbose      = FALSE
  ))

  # two rotations: A and B share one cycle, C follows another
  testthat::expect_equal(nrow(res), 2)

  # the most widespread rotation comes first
  testthat::expect_equal(res$n.field, c(2L, 1L))

  P <- res[res$n.field == 2, ]
  Q <- res[res$n.field == 1, ]

  testthat::expect_equal(P$surf.total, 10)
  testthat::expect_equal(Q$surf.total, 5)
  testthat::expect_equal(P$surf.mean, 5)
  testthat::expect_equal(P$surf.median, 5)
  testthat::expect_equal(P$surf.sd, round(stats::sd(c(2, 8)), 2))

  # the cycle length is reported alongside
  testthat::expect_equal(P$n.cycle, 3L)
  testthat::expect_equal(Q$n.cycle, 2L)
})


test_that("rotations.statistics() weights the C-factor by surface", {

  res <- as.data.frame(rotations.statistics(
    df.rotations = make.long.term(),
    digits.Cfac  = 3,
    save.result  = FALSE,
    verbose      = FALSE
  ))

  P <- res[res$n.field == 2, ]

  # every field alike: (0.10 + 0.30) / 2
  testthat::expect_equal(P$Cfac.mean, 0.2)

  # weighted by area: (0.10 * 2 + 0.30 * 8) / 10 - the large field dominates
  testthat::expect_equal(P$Cfac.surf.weighted, 0.26)

  # the two answer different questions, and diverge here
  testthat::expect_false(P$Cfac.mean == P$Cfac.surf.weighted)

  testthat::expect_equal(P$Cfac.median, 0.2)
  testthat::expect_equal(P$Cfac.sd, round(stats::sd(c(0.10, 0.30)), 3))
  testthat::expect_equal(P$Cfac.cumulated, 0.4)
})


test_that("rotations.statistics() returns NA standard deviations for a lone field", {

  res <- as.data.frame(rotations.statistics(
    df.rotations = make.long.term(),
    digits.Cfac  = 3,
    save.result  = FALSE,
    verbose      = FALSE
  ))

  Q <- res[res$n.field == 1, ]

  # a sample standard deviation is undefined on a single value
  testthat::expect_true(is.na(Q$surf.sd))
  testthat::expect_true(is.na(Q$Cfac.sd))

  # the other statistics are still the field's own values
  testthat::expect_equal(Q$Cfac.mean, 0.2)
  testthat::expect_equal(Q$Cfac.surf.weighted, 0.2)
})


test_that("rotations.statistics() can group the raw successions instead", {

  # without the recognition, the two phases of pattern P count separately
  res <- as.data.frame(rotations.statistics(
    df.rotations   = make.long.term(),
    detect.pattern = FALSE,
    digits.Cfac    = 3,
    save.result    = FALSE,
    verbose        = FALSE
  ))

  testthat::expect_equal(nrow(res), 3)
  testthat::expect_true(all(res$n.field == 1L))

  # grouping is then on the raw succession, and no cycle length is reported
  testthat::expect_true("rotation.crop_name" %in% names(res))
  testthat::expect_false("n.cycle" %in% names(res))
})


test_that("rotations.statistics() omits the surface statistics when there is no surface", {

  no.surface <- make.long.term()
  no.surface$area_ha <- NULL

  res <- as.data.frame(rotations.statistics(
    df.rotations = no.surface,
    digits.Cfac  = 3,
    save.result  = FALSE,
    verbose      = FALSE
  ))

  testthat::expect_false(any(grepl("^surf\\.", names(res))))
  testthat::expect_false("Cfac.surf.weighted" %in% names(res))

  # the field count and the C-factor statistics are still produced
  testthat::expect_equal(res$n.field, c(2L, 1L))
  testthat::expect_equal(res[res$n.field == 2, ]$Cfac.mean, 0.2)
})


test_that("rotations.statistics() validates its arguments", {

  long.term <- make.long.term()

  # no succession to group on
  testthat::expect_error(
    rotations.statistics(data.frame(field.id = "A", Cfac = 1), save.result = FALSE),
    "No crop succession column"
  )
  # no long-term C-factor to describe
  no.Cfactor <- long.term
  no.Cfactor[["rel.Cfac.rotation_2021-2025"]] <- NULL
  testthat::expect_error(
    rotations.statistics(no.Cfactor, save.result = FALSE),
    "No long-term C-factor column"
  )
  # a C-factor column that does not exist
  testthat::expect_error(
    rotations.statistics(long.term, col.Cfactor = "absent", save.result = FALSE),
    "was not found in"
  )
  testthat::expect_error(rotations.statistics(long.term[0, ], save.result = FALSE), "is empty")
})


test_that("rotations.statistics() describes the rotations of the example area", {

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

  res <- as.data.frame(suppressMessages(rotations.statistics(
    df.rotations = long.term,
    digits.Cfac  = 3,
    save.result  = FALSE,
    verbose      = FALSE
  )))

  # five fields, but only three distinct rotations
  testthat::expect_equal(nrow(res), 3)
  testthat::expect_equal(sum(res$n.field), 5L)
  testthat::expect_equal(res$n.field, c(2L, 2L, 1L))

  # ordered from the most to the least widespread: two rotations hold two
  # fields each, the larger surface first
  testthat::expect_equal(res$surf.total, c(3.78 + 5.09, 2.26 + 1.73, 4.21))
  testthat::expect_true(all(diff(res$n.field) <= 0))

  # the whole area is accounted for, once
  testthat::expect_equal(sum(res$surf.total), 2.26 + 3.78 + 1.73 + 5.09 + 4.21)

  # the potato/maize rotation of TCC000002 and TCC000004
  potato <- res[res$pattern.rotation.crop_code == "115 > 602 > 411", ]
  testthat::expect_equal(potato$n.cycle, 3L)
  testthat::expect_equal(potato$Cfac.mean, round(mean(c(0.280, 0.234)), 3))
  testthat::expect_equal(
    potato$Cfac.surf.weighted,
    round((0.280 * 3.78 + 0.234 * 5.09) / (3.78 + 5.09), 3)
  )

  # every C-factor stays within its physical bounds
  testthat::expect_true(all(res$Cfac.mean >= 0 & res$Cfac.mean <= 1))
  testthat::expect_true(all(res$Cfac.surf.weighted >= 0 & res$Cfac.surf.weighted <= 1))

  # without the pattern recognition, the same area shows five rotations
  raw <- suppressMessages(rotations.statistics(
    df.rotations   = long.term,
    detect.pattern = FALSE,
    save.result    = FALSE,
    verbose        = FALSE
  ))
  testthat::expect_equal(nrow(raw), 5)
})
