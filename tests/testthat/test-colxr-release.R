test_that("the newest COL XR without an export gets one requested", {
  local_mocked_bindings(readLines = function(...) '{"result":[
    {"key":2,"alias":"COL26.9 XR","issued":"2026-09-25"},
    {"key":1,"alias":"COL26.8 XR","issued":"2026-08-26"},
    {"key":9,"alias":"Other XR","issued":"2026-09-30"}]}', .package = "base")
  requested <- character()
  rel <- colxr_latest_release(
    verbose = FALSE, export_ready = function(key) FALSE,
    request_export = function(key) {
      requested <<- c(requested, key)
      TRUE
    }
  )
  expect_equal(rel$alias, "COL26.9 XR")
  expect_equal(requested, "2")

  requested <- character()
  rel <- colxr_latest_release(
    verbose = FALSE, export_ready = function(key) key == "1",
    request_export = function(key) {
      requested <<- c(requested, key)
      FALSE
    }
  )
  expect_equal(rel$key, "1")
  expect_equal(requested, "2")

  expect_error(colxr_latest_release(verbose = FALSE,
                                    export_ready = function(key) FALSE,
                                    request_export = function(key) FALSE),
               "downloadable export")
})

test_that("an export request without a GBIF account returns FALSE", {
  old <- Sys.getenv(c("GBIF_USER", "GBIF_PWD"), unset = NA)
  on.exit(for (v in names(old)) {
    if (is.na(old[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(old[v]))
  })
  Sys.unsetenv(c("GBIF_USER", "GBIF_PWD"))
  expect_false(colxr_request_export("1", verbose = FALSE))
})

test_that("COL XR takes a publication reference only where ID, name and author agree", {
  out <- data.frame(taxon_id = c("8MN6", "8MN7", "X1", "Z9"),
                    canonical_name = c("Absinthium vulgare", "Absinthium vulgare",
                                       "Aaptos nigra", "Nova species"),
                    authorship = c("(L.) Dulac", "Lam.", "Bowerbank", NA),
                    stringsAsFactors = FALSE)
  pub <- data.frame(taxon_id = c("8MN6", "8MN7", "X1"),
                    canonical_name = c("Absinthium vulgare", "Absinthium vulgare",
                                       "Aaptos niger"),
                    authorship = c("(L.) Dulac", "Lam.", "Bowerbank"),
                    name_published_in = c("Dulac. Fl. Hautes-Pyrenees 502 (1867).",
                                          "Lam. Fl. Franc.", "Ref"),
                    year = c(1867L, NA, 1873L), stringsAsFactors = FALSE)
  got <- colxr_attach_publications(out, pub)
  expect_equal(got$name_published_in,
               c("Dulac. Fl. Hautes-Pyrenees 502 (1867).", "Lam. Fl. Franc.",
                 NA, NA))
  expect_identical(got$year, c(1867L, NA, NA, NA))
})

test_that("the export job read prefers classification, then the newest", {
  job <- function(created, classification, synonyms = TRUE, format = "dwca",
                  root = NULL) {
    list(created = created, download = paste0("https://dl/", created, ".zip"),
         request = list(format = format, synonyms = synonyms,
                        classification = classification, root = root))
  }
  jobs <- list(
    job("2026-10-05", FALSE),
    job("2026-09-03", TRUE),
    job("2026-09-01", TRUE),
    job("2026-10-06", TRUE, format = "coldp"),
    job("2026-10-07", TRUE, root = "X"),
    job("2026-10-08", TRUE, synonyms = FALSE)
  )
  expect_identical(colxr_export_job("1", jobs = jobs),
                   list(url = "https://dl/2026-09-03.zip",
                        classification = TRUE))
  expect_identical(colxr_export_job("1", jobs = jobs[c(1L, 4L)]),
                   list(url = "https://dl/2026-10-05.zip",
                        classification = FALSE))
  expect_null(colxr_export_job("1", jobs = jobs[4:6]))
})

test_that("an export without classification columns needs the parent table", {
  df <- data.frame(`dwc:taxonID` = "1", `dwc:scientificName` = "Aa bb",
                   `dwc:taxonRank` = "species", check.names = FALSE)
  expect_error(normalize_colxr(df, verbose = FALSE), "without classification")
  cls <- data.frame(taxonID = "1", kingdom = "Plantae", phylum = NA,
                    class = NA, order = NA, family = "Aaceae", genus = "Aa")
  out <- normalize_colxr(df, classification = cls, verbose = FALSE)
  expect_identical(out$family, "Aaceae")
  expect_identical(out$genus, "Aa")
})

test_that("an extended export's authorship is stripped from the name", {
  df <- data.frame(taxonID = "1",
                   scientificName = "Cryptoripersia loweri (Brookes, 1976)",
                   scientificNameAuthorship = "(Brookes, 1976)",
                   specificEpithet = "loweri", taxonRank = "species",
                   kingdom = "Animalia", family = "Pseudococcidae",
                   genus = "Cryptoripersia")
  out <- normalize_colxr(df, verbose = FALSE)
  expect_identical(out$canonical_name, "Cryptoripersia loweri")
  expect_identical(out$authorship, "(Brookes, 1976)")
})

test_that("the classification is rebuilt from parentNameUsageID", {
  tsv <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(
    paste("dwc:taxonID", "dwc:parentNameUsageID", "dwc:acceptedNameUsageID",
          "dwc:taxonomicStatus", "dwc:taxonRank", "dwc:scientificName",
          "dwc:scientificNameAuthorship", sep = "	"),
    paste("K", "", "", "accepted", "kingdom", "Plantae", "", sep = "	"),
    paste("F", "K", "", "accepted", "family", "Fagaceae", "", sep = "	"),
    paste("G", "F", "", "accepted", "genus", "Quercus", "L.", sep = "	"),
    paste("S", "G", "", "accepted", "species", "Quercus robur", "L.",
          sep = "	"),
    paste("Y", "", "S", "synonym", "species", "Robur pedunculata", "Ehrh.",
          sep = "	")
  ), tsv)
  cls <- colxr_parent_classification(tsv, verbose = FALSE)
  row <- function(id) cls[cls$taxonID == id, ]
  expect_identical(row("S")$family, "Fagaceae")
  expect_identical(row("S")$kingdom, "Plantae")
  expect_identical(row("S")$genus, "Quercus")
  expect_identical(row("Y")$family, "Fagaceae")
  expect_identical(row("Y")$genus, "Robur")
  expect_true(is.na(row("F")$genus))
})
