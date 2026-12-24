# Records of one trait in several units are brought to one before they are
# pooled per species.

test_that(".unit_factor converts within a dimension and refuses across", {
  expect_equal(.unit_factor(c("cm", "mm", "m", "ft", "\u00b5m"), "cm"),
               c(1, 0.1, 100, 30.48, 1e-4))
  expect_equal(.unit_factor(c("mm yr^-1", "mm month^-1", "mm per 6 months^-1",
                              "cm 6months^-1"), "mm yr^-1"),
               c(1, 12, 2, 20))
  expect_equal(.unit_factor(c("g mL^-1", "g cm-3"), "g cm^-3"), c(1, 1))
  expect_equal(.unit_factor("mm^2", "cm^2"), 0.01)
  expect_equal(.unit_factor(c("g yr^-1", "%", "cat"), "mm yr^-1"),
               rep(NA_real_, 3L))
})

test_that(".harmonise_units converts, drops other quantities, leaves the rest", {
  long <- data.frame(
    name  = letters[1:8],
    trait = c(rep("Height", 5), rep("Cover", 2), "Height"),
    value = c("10", "200", "1", "7", "3", "5", "6", "tall"),
    unit  = c("cm", "mm", "m", "g", "", "%", "n", "cat")
  )
  out <- .harmonise_units(long, c(Height = "cm"))
  expect_equal(out$name, c("a", "b", "c", "e", "f", "g", "h"))
  expect_equal(out$value, c("10", "20", "100", "3", "5", "6", "tall"))
  expect_false("unit" %in% names(out))
})

test_that("parse_octocoral pools heights in one unit", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  utils::write.csv(data.frame(
    specie_name = "Paragorgia arborea", trait_name = "Colony height",
    standard_unit = c("cm", "m", "mm"), value = c("90", "1", "1100")
  ), f, row.names = FALSE)
  out <- parse_octocoral(f)
  expect_equal(out$colony_height, 100)
  expect_equal(out$colony_height_max, 110)
})

test_that("parse_coral_traits brings growth to mm per year and keeps years", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  utils::write.csv(data.frame(
    specie_name = "Porites lobata",
    trait_name = c("Growth rate", "Growth rate", "Growth rate", "Year"),
    standard_unit = c("mm yr^-1", "mm month^-1", "g month^-1", "cat"),
    value = c("12", "1", "500", "1980")
  ), f, row.names = FALSE)
  out <- parse_coral_traits(f)
  expect_equal(out$growth_rate_mm_yr, 12)
  expect_equal(out$year, 1980)
})

test_that("parse_algae_traits reads the body size in its unit", {
  dir <- tempfile("algae")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::write.csv(data.frame(
    scientificName = c("Acrosorium venulosum", "Ulva lactuca", "Fucus spiralis"),
    measurementType = "Body size",
    measurementValue = c("150", "2", "10-20"),
    measurementUnit = c("mm", "m", "cm")
  ), file.path(dir, "traits.csv"), row.names = FALSE)
  out <- parse_algae_traits(dir)
  expect_equal(out$body_size_cm, c(15, 200, 15))
})
