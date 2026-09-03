
# 'rotations.summary()' distils the per-rotation table of rotations.statistics()
# to the leading rotations on a chosen metric, cut off at a fixed number ('n')
# or once they cumulatively reach a share of that metric ('prop').

make.stats <- function() {
  s <- data.frame(
    pattern.rotation.crop_name = paste0("rot", 1:6),
    n.field    = c(12L, 8L, 5L, 3L, 2L, 1L),
    surf.total = c(120, 60, 40, 15, 10, 5),
    Cfac.mean  = c(0.22, 0.31, 0.10, 0.28, 0.05, 0.40),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  s$surf.pct <- round(100 * s$surf.total / sum(s$surf.total), 1)
  s
}


test_that("rotations.summary() keeps the top n, ranked by the metric", {

  res <- rotations.summary(make.stats(), by = "surf.total", n = 3,
                           save.result = FALSE, verbose = FALSE)

  testthat::expect_equal(nrow(res), 3)
  # largest surface first
  testthat::expect_equal(res$surf.total, c(120, 60, 40))
  testthat::expect_equal(res$pattern.rotation.crop_name, c("rot1", "rot2", "rot3"))
  # every original column is preserved
  testthat::expect_true(all(names(make.stats()) %in% names(res)))
})


test_that("rotations.summary() adds a cumulative share for an additive metric", {

  res <- rotations.summary(make.stats(), by = "surf.total", n = 3,
                           save.result = FALSE, verbose = FALSE)

  # cum.pct is the running share of the whole region's surface (250 ha total)
  testthat::expect_true("cum.pct" %in% names(res))
  testthat::expect_equal(res$cum.pct, round(100 * cumsum(c(120, 60, 40)) / 250, 1))

  # it sits right after the ranking column
  testthat::expect_equal(which(names(res) == "cum.pct"),
                         which(names(res) == "surf.total") + 1L)
})


test_that("rotations.summary() cuts off at a cumulative share", {

  # surfaces 120/60/40/15/10/5 of 250 -> shares 48, 72, 88, ...
  res <- rotations.summary(make.stats(), by = "surf.total", prop = 0.70,
                           save.result = FALSE, verbose = FALSE)

  # the row crossing 70 % is included, so two rotations (48 % then 72 %)
  testthat::expect_equal(nrow(res), 2)
  testthat::expect_equal(tail(res$cum.pct, 1), 72)

  # a threshold met exactly on the first row keeps a single rotation
  one <- rotations.summary(make.stats(), by = "surf.total", prop = 0.48,
                           save.result = FALSE, verbose = FALSE)
  testthat::expect_equal(nrow(one), 1)

  # prop = 1 keeps them all
  all.rot <- rotations.summary(make.stats(), by = "surf.total", prop = 1,
                               save.result = FALSE, verbose = FALSE)
  testthat::expect_equal(nrow(all.rot), 6)
})


test_that("rotations.summary() ranks by highest and lowest", {

  hi <- rotations.summary(make.stats(), by = "Cfac.mean", order = "highest", n = 2,
                          save.result = FALSE, verbose = FALSE)
  testthat::expect_equal(hi$Cfac.mean, c(0.40, 0.31))

  lo <- rotations.summary(make.stats(), by = "Cfac.mean", order = "lowest", n = 2,
                          save.result = FALSE, verbose = FALSE)
  testthat::expect_equal(lo$Cfac.mean, c(0.05, 0.10))

  # a non-additive metric gets no cumulative column
  testthat::expect_false("cum.pct" %in% names(hi))
})


test_that("rotations.summary() sends NA metric values to the bottom", {

  s <- make.stats()
  s$Cfac.mean[c(1, 3)] <- NA_real_

  hi <- rotations.summary(s, by = "Cfac.mean", order = "highest", n = 6,
                          save.result = FALSE, verbose = FALSE)
  # the two NA rows are last, whichever the direction
  testthat::expect_true(all(is.na(tail(hi$Cfac.mean, 2))))

  lo <- rotations.summary(s, by = "Cfac.mean", order = "lowest", n = 6,
                          save.result = FALSE, verbose = FALSE)
  testthat::expect_true(all(is.na(tail(lo$Cfac.mean, 2))))
})


test_that("rotations.summary() validates its arguments", {

  s <- make.stats()

  # neither n nor prop, or both
  testthat::expect_error(rotations.summary(s, by = "surf.total"), "exactly one")
  testthat::expect_error(rotations.summary(s, by = "surf.total", n = 2, prop = 0.5), "exactly one")

  # prop on a non-additive column
  testthat::expect_error(
    rotations.summary(s, by = "Cfac.mean", prop = 0.7),
    "not additive"
  )
  # prop out of range
  testthat::expect_error(rotations.summary(s, by = "surf.total", prop = 1.5), "in \\(0, 1\\]")

  # a column that does not exist, or is not numeric
  testthat::expect_error(rotations.summary(s, by = "absent", n = 1), "was not found")
  testthat::expect_error(rotations.summary(s, by = "pattern.rotation.crop_name", n = 1), "must be a numeric")

  # empty input
  testthat::expect_error(rotations.summary(s[0, ], by = "surf.total", n = 1), "is empty")
})


test_that("rotations.summary() saves only when asked to", {

  s   <- make.stats()
  dir <- file.path(tempdir(), "fieldcoveR-summary-save")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  unlink(list.files(dir, full.names = TRUE))

  expected <- file.path(dir, "Cfactor_rotations-summary_test.csv")

  rotations.summary(s, by = "surf.total", n = 2, save.dir = dir, note = "test",
                    save.result = FALSE, verbose = FALSE)
  testthat::expect_false(file.exists(expected))

  rotations.summary(s, by = "surf.total", n = 2, save.dir = dir, note = "test",
                    save.result = TRUE, verbose = FALSE)
  testthat::expect_true(file.exists(expected))

  # 'return.result = FALSE' still saves, returns nothing
  testthat::expect_null(
    rotations.summary(s, by = "surf.total", n = 2, save.dir = dir, note = "test",
                      save.result = TRUE, return.result = FALSE, verbose = FALSE)
  )

  unlink(dir, recursive = TRUE)
})


test_that("rotations.summary() reads a CSV path and works on real statistics", {

  years <- 2021:2025
  long.term <- suppressMessages(fieldcoveR::compute.rotations.Cfactor(
    df.Cfactor = lapply(years, function(y) {
      system.file("extdata", paste0("example_field_merged_", y, ".csv"), package = "fieldcoveR")
    }),
    col.df.crops.type = c("crop_code", "crop_name"),
    col.df.crops.surf = "area_ha",
    digits.Cfac = 3, save.result = FALSE, verbose = FALSE
  ))
  st <- suppressMessages(fieldcoveR::rotations.statistics(long.term, save.result = FALSE, verbose = FALSE))

  res <- suppressMessages(rotations.summary(st, by = "surf.total", prop = 0.6,
                                            save.result = FALSE, verbose = FALSE))
  # the biggest rotation of the area comes first, and the cumulative share grows
  testthat::expect_equal(res$pattern.rotation.crop_code[[1]], "115 > 602 > 411")
  testthat::expect_true(all(diff(res$cum.pct) > 0))
  testthat::expect_true(tail(res$cum.pct, 1) >= 60)

  # via a CSV path
  f <- file.path(tempdir(), "fieldcoveR-summary-stats.csv")
  utils::write.csv(st, f, row.names = FALSE)
  from.file <- suppressMessages(rotations.summary(f, by = "surf.total", prop = 0.6,
                                                  save.result = FALSE, verbose = FALSE))
  testthat::expect_equal(nrow(from.file), nrow(res))
  file.remove(f)
})
