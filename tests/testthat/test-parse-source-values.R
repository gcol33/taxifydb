# How source values reach the enrichment tables: missing-value codes, repeated
# records, names shared between languages.

write_source <- function(df, env = parent.frame()) {
  f <- tempfile(fileext = ".csv")
  withr::defer(unlink(f), envir = env)
  utils::write.csv(df, f, row.names = FALSE, na = "")
  f
}

test_that(".as_num_loose reads one number per cell and no codes", {
  expect_equal(
    .as_num_loose(c("12 mm", "<5", "1,200", "40%", "0,5", "1.5e3", "3cm",
                    "-2.5", "~ 7")),
    c(12, 5, 1200, 40, 0.5, 1500, 3, -2.5, 7))
  expect_true(all(is.na(
    .as_num_loose(c("C3", "1-2", "2,3", "1 (2)", "5 to 8", "", NA, "tall")))))
  expect_false(.mostly_numeric(c("C3", "C4", "C3")))
})

test_that("parse_griis keeps Namibia, whose country code is NA", {
  f <- write_source(data.frame(
    species = c("Prosopis glandulosa", "Prosopis glandulosa"),
    countryCode_alpha2 = c("NA", "ZA"),
    isInvasive = c("INVASIVE", "NULL"),
    establishmentMeans = c("ALIEN", "CRYPTOGENIC|UNCERTAIN"),
    habitat = c("NA", "terrestrial")))
  out <- parse_griis(f)
  expect_equal(out$invasive_status[out$country_code == "NA"], "invasive")
  expect_equal(out$establishmentmeans[out$country_code == "ZA"],
               "CRYPTOGENIC|UNCERTAIN")
  expect_true(is.na(out$habitat[out$country_code == "NA"]))
})

test_that("parse_griis reports a species invasive when any record does", {
  f <- write_source(data.frame(
    species = "Acacia dealbata", countryCode_alpha2 = "PT",
    isInvasive = c("NULL", "INVASIVE"), establishmentMeans = "ALIEN"))
  out <- parse_griis(f)
  expect_equal(nrow(out), 1L)
  expect_equal(out$invasive_status, "invasive")
})

test_that("a common name shared by two languages is kept in both", {
  dir <- withr::local_tempdir()
  ncbi <- file.path(dir, "ncbi")
  dir.create(ncbi)
  writeLines(c(
    "10090\t|\tMus musculus\t|\t\t|\tscientific name\t|",
    "10090\t|\thouse mouse\t|\t\t|\tgenbank common name\t|",
    "10090\t|\tmouse\t|\t\t|\tcommon name\t|"), file.path(ncbi, "names.dmp"))
  dir.create(file.path(dir, "gbif"))
  local_mocked_bindings(parse_gbif_common_names = function(...) data.frame(
    canonical_name = "Mus musculus", lang = c("en", "nl"),
    common_name = "mouse"))
  out <- parse_common_names(dir)
  expect_setequal(paste(out$lang, out$common_name),
                  c("en mouse", "nl mouse", "NA house mouse"))
})

test_that("parse_gmpd counts an unnamed parasite only where no other is named", {
  f <- write_source(data.frame(
    HostCorrectedName = c("Alces alces", "Alces alces", "Alces alces",
                          "no binomial name"),
    ParasiteCorrectedName = c("Fasciola hepatica", "no binomial name",
                              "no binomial name", "Fasciola hepatica"),
    ParType = c("Helminth", "Helminth", "Prion", "Helminth"),
    Prevalence = 0.5, Group = "ungulates"))
  out <- parse_gmpd(f)
  expect_equal(out$canonical_name, "Alces alces")
  expect_equal(out$n_helminth, 1L)
  expect_equal(out$n_prion, 1L)
  expect_equal(out$parasite_richness, 2L)
})

test_that("parse_pelagic reads -9999 as missing", {
  f <- write_source(data.frame(
    sci_name = c("Thunnus alalunga", "Mola mola"),
    depth_min = c(-9999, 0), depth_max = c(600, 480),
    body_shape = c("-9999", "deep"), silver = c(1, -9999)))
  out <- parse_pelagic(f)
  expect_equal(out$depth_min_m, c(NA, 0))
  expect_equal(out$body_shape, c(NA, "deep"))
  expect_equal(out$silver, c(1, NA))
})

test_that("parse_repttraits keeps the No of a yes-no trait", {
  f <- write_source(data.frame(
    Species = c("Lacerta agilis", "Podarcis lilfordi"),
    `Insular/endemic (yes or no)` = c("No", "Yes"),
    Diet = c("Carnivorous", "NA"), check.names = FALSE))
  out <- parse_repttraits(f)
  expect_equal(out$insular_endemic, c("No", "Yes"))
  expect_equal(out$diet, c("Carnivorous", NA))
})

test_that("parse_wcvp finds its files by name, not by folder", {
  skip_if_not_installed("data.table")
  dir <- file.path(withr::local_tempdir(), "names_and_distribution")
  dir.create(dir)
  utils::write.table(
    data.frame(plant_name_id = 1L, accepted_plant_name_id = 1L,
               taxon_name = "Poa annua", taxon_status = "Accepted"),
    file.path(dir, "wcvp_names.csv"), sep = "|", row.names = FALSE)
  utils::write.table(
    data.frame(plant_name_id = 1L, area_code_l3 = "AUT", introduced = 0L,
               extinct = 0L, location_doubtful = 0L),
    file.path(dir, "wcvp_distribution.csv"), sep = "|", row.names = FALSE)
  out <- parse_wcvp(dir)
  expect_equal(out$canonical_name, "Poa annua")
  expect_equal(out$tdwg_code, "AUT")
})

test_that(".plazi_to_num reads a comma after a leading zero as the decimal mark", {
  expect_equal(.plazi_to_num("0,125"), 0.125)
  expect_equal(.plazi_to_num("1,250"), 1250)
  expect_equal(.plazi_to_num("2,5"), 2.5)
})
