# The weekly freshness check can only answer its question if both sides of the
# comparison speak the same language. The recorded `source_version` is this
# package's release string ("2020.1") and an upstream counter is whatever the
# host counts in ("6"), so comparing those reports every Figshare-sourced entry
# as outdated forever. What makes the comparison meaningful is the identity the
# host gave the version a build actually read, written down at build time.
#
# The probes themselves reach the network; everything below is the wiring around
# them, tested offline through the injectable `probe` argument.

test_that("a source host picks its probe, and api.gbif wins over gbif", {
  expect_equal(
    .upstream_probe_for("https://zenodo.org/api/records/16959762/files/x/content"),
    "check_zenodo_version")
  expect_equal(
    .upstream_probe_for("https://api.figshare.com/v2/file/download/12345"),
    "check_figshare_version")
  # api.gbif.org contains gbif.org, so the order of the table is load-bearing.
  expect_equal(
    .upstream_probe_for("https://api.gbif.org/v1/dataset/abc"),
    "check_gbif_api_version")
  expect_equal(
    .upstream_probe_for("https://hosted-datasets.gbif.org/eBird/x.zip"),
    "check_last_modified")
  expect_null(.upstream_probe_for("https://example.org/traits.csv"))
  expect_null(.upstream_probe_for(NULL))
})

test_that("an unprobed host resolves to no identity at all", {
  expect_null(probe_upstream_identity("https://example.org/traits.csv"))
})

test_that("the recorded identity decides freshness", {
  entry <- list(source_url = "https://api.figshare.com/v2/file/download/1",
                source_version = "2020.1", upstream_id = "4")
  probe <- function(url, record) list(id = "6", version = "6", url = "u")

  res <- check_enrichment_source_version(entry, probe = probe)
  expect_true(res$outdated)
  expect_equal(res$built_id, "4")
  expect_equal(res$upstream_version, "6")

  entry$upstream_id <- "6"
  expect_false(check_enrichment_source_version(entry, probe = probe)$outdated)
})

test_that("a pinned source answers without a recorded identity", {
  # Zenodo names the record in the URL, so a build that predates upstream_id is
  # still checkable: the pinned record is the identity it read.
  entry <- list(source_url = "https://zenodo.org/api/records/14056760/files/x",
                source_version = "2024.1")
  probe <- function(url, record) list(id = "16959762", version = "2025-08-27",
                              pinned = "14056760", url = "u")

  res <- check_enrichment_source_version(entry, probe = probe)
  expect_true(res$outdated)
  expect_equal(res$built_id, "14056760")
})

test_that("an entry with nothing to compare reports unknown, not outdated", {
  entry <- list(source_url = "https://api.figshare.com/v2/file/download/1",
                source_version = "2020.1")
  probe <- function(url, record) list(id = "6", version = "6", url = "u")

  res <- check_enrichment_source_version(entry, probe = probe)
  expect_true(is.na(res$outdated))
  expect_match(res$note, "no upstream identity recorded")
  # The upstream side is still reported: it is the half that is known.
  expect_equal(res$upstream_version, "6")
})

test_that("a host with no probe is reported apart from one that failed", {
  # Two different jobs: the first needs a probe written, the second needs the
  # recorded URL looked at (a Figshare download id the API no longer knows).
  uncovered <- list(source_url = "https://example.org/traits.csv",
                    source_version = "2020.1", upstream_id = "4")
  res <- check_enrichment_source_version(uncovered, probe = function(url, record) NULL)
  expect_true(is.na(res$outdated))
  expect_match(res$note, "no version check for source host")
  expect_equal(res$built_id, "4")

  unreadable <- list(source_url = "https://ndownloader.figshare.com/files/8828578",
                     source_version = "1.0")
  res <- check_enrichment_source_version(unreadable, probe = function(url, record) NULL)
  expect_true(is.na(res$outdated))
  expect_match(res$note, "could not be read")
})

test_that("a static entry is skipped without reaching the network", {
  entry <- list(source_url = "https://zenodo.org/api/records/1/files/x",
                source_version = "2020.1", static = TRUE)
  probe <- function(url, record) stop("the network must not be reached here")

  res <- check_enrichment_source_version(entry, probe = probe)
  expect_false(res$outdated)
  expect_equal(res$note, "static dataset, skipped")
})

test_that("the built identity travels from meta.json into the manifest entry", {
  dir <- withr::local_tempdir()
  vtr <- file.path(dir, "thermofresh.vtr")

  build_enrichment_vtr(
    data.frame(canonical_name = c("Salmo trutta", "Perca fluviatilis"),
               ctmax = c(26.5, 33.1), ctmin = c(0.5, 1.2),
               ltmax = c(27.0, 34.0), ltmin = c(0.1, 0.8)),
    vtr, name = "thermofresh", version = "2025.1",
    source_url = "https://zenodo.org/api/records/16959762/files/x/content",
    upstream_id = "16959762", license = "CC BY 4.0")

  meta <- jsonlite::read_json(file.path(dir, "meta.json"),
                              simplifyVector = TRUE)
  expect_equal(meta$upstream_id, "16959762")

  mf <- file.path(dir, "manifest.json")
  jsonlite::write_json(list(schema_version = 2L, backends = list(),
                            enrichments = list()),
                       mf, pretty = TRUE, auto_unbox = TRUE)
  update_enrichment_manifest(mf, "thermofresh", vtr, release_version = "2026.08")

  entry <- jsonlite::read_json(mf, simplifyVector = FALSE)$enrichments$thermofresh
  expect_equal(entry$upstream_id, "16959762")
})

test_that("a runtime citation is rewritten when the build changes source", {
  dir <- withr::local_tempdir()
  vtr <- file.path(dir, "thermofresh.vtr")
  build_enrichment_vtr(
    data.frame(canonical_name = "Salmo trutta", ctmax = 26.5, ctmin = 0.5,
               ltmax = 27.0, ltmin = 0.1),
    vtr, name = "thermofresh", version = "2025.1",
    source_url = "https://zenodo.org/api/records/16959762/files/x/content",
    source_doi = "10.5281/zenodo.16959762", upstream_id = "16959762",
    license = "CC BY 4.0", attribution = "ThermoFresh v1.0, record 16959762.")

  mf <- file.path(dir, "manifest.json")
  jsonlite::write_json(
    list(schema_version = 2L, backends = list(),
         enrichments = list(thermofresh = list(
           source_url = "https://zenodo.org/api/records/14056760/files/x/content",
           source_doi = "10.5281/zenodo.14056760",
           species_col = "species",
           citation = "Freshwater thermal-tolerance database, record 14056760."))),
    mf, pretty = TRUE, auto_unbox = TRUE)

  update_enrichment_manifest(mf, "thermofresh", vtr, release_version = "2026.08",
                             runtime = TRUE)
  entry <- jsonlite::read_json(mf, simplifyVector = FALSE)$enrichments$thermofresh

  expect_equal(entry$citation, "ThermoFresh v1.0, record 16959762.")
  # Curation unrelated to the source is still preserved.
  expect_equal(entry$species_col, "species")
})

test_that("a curated citation survives a release that keeps its source", {
  dir <- withr::local_tempdir()
  vtr <- file.path(dir, "woodiness.vtr")
  build_enrichment_vtr(
    data.frame(canonical_name = "Quercus robur", woody = TRUE),
    vtr, name = "woodiness", version = "2026.08",
    source_url = "https://example.org/woodiness.csv", license = "CC0",
    attribution = "Generated attribution.")

  mf <- file.path(dir, "manifest.json")
  jsonlite::write_json(
    list(schema_version = 2L, backends = list(),
         enrichments = list(woodiness = list(
           source_url = "https://example.org/woodiness.csv",
           citation = "Zanne et al. (2014), curated by hand."))),
    mf, pretty = TRUE, auto_unbox = TRUE)

  update_enrichment_manifest(mf, "woodiness", vtr, release_version = "2026.08",
                             runtime = TRUE)
  entry <- jsonlite::read_json(mf, simplifyVector = FALSE)$enrichments$woodiness

  expect_equal(entry$citation, "Zanne et al. (2014), curated by hand.")
})

test_that("a composite source keeps its citation while a part is unchanged", {
  dir <- withr::local_tempdir()
  vtr <- file.path(dir, "names.vtr")
  build_enrichment_vtr(
    data.frame(canonical_name = "Quercus robur", common_name = "oak"),
    vtr, name = "names", version = "2026.10",
    source_url = "https://a.org/gbif.zip ; https://b.org/ncbi_2026-10-01.zip",
    license = "CC0", attribution = "Generated attribution.")

  write_entry <- function(url) {
    mf <- file.path(dir, "manifest.json")
    jsonlite::write_json(
      list(schema_version = 2L, backends = list(),
           enrichments = list(names = list(
             source_url = url,
             citation = list(key = "gbif", doi = "10.15468/39omei")))),
      mf, pretty = TRUE, auto_unbox = TRUE)
    update_enrichment_manifest(mf, "names", vtr, release_version = "2026.10",
                               runtime = TRUE)
    jsonlite::read_json(mf, simplifyVector = FALSE)$enrichments$names$citation
  }

  kept <- write_entry("https://a.org/gbif.zip ; https://b.org/ncbi_2026-09-01.zip")
  expect_equal(kept$doi, "10.15468/39omei")
  moved <- write_entry("https://c.org/other.zip ; https://b.org/ncbi_2026-09-01.zip")
  expect_equal(moved, "Generated attribution.")
})

test_that("a build with no upstream identity writes no field to carry", {
  dir <- withr::local_tempdir()
  vtr <- file.path(dir, "local.vtr")

  build_enrichment_vtr(
    data.frame(canonical_name = "Salmo trutta", ctmax = 26.5),
    vtr, name = "local", version = "2026.08",
    source_url = "https://example.org/traits.csv", license = "CC0")

  meta <- jsonlite::read_json(file.path(dir, "meta.json"),
                              simplifyVector = FALSE)
  expect_false("upstream_id" %in% names(meta))
})

test_that("GitHub raw files and bare Dryad DOIs have probes", {
  expect_equal(
    .upstream_probe_for("https://raw.githubusercontent.com/o/r/main/x.csv"),
    "check_github_version")
  expect_equal(.upstream_probe_for("10.5061/dryad.1cv08"),
               "check_dryad_version")
  expect_equal(.upstream_probe_for("https://doi.org/10.5061/dryad.fn2z34tq1"),
               "check_dryad_version")
})

test_that("a pinned identity outranks a recorded one", {
  # A URL that names a fixed file is what the build read, so an upstream_id
  # recorded under an older identity scheme cannot make it look stale.
  entry <- list(source_url = "https://zenodo.org/api/records/1/files/a.csv",
                source_version = "2.2", upstream_id = "1")
  probe <- function(url, record) {
    list(id = "md5:aa", version = "v2.2", pinned = "md5:aa", url = "u")
  }
  expect_false(check_enrichment_source_version(entry, probe = probe)$outdated)
})

test_that("a floating source older than its build is current", {
  entry <- list(source_url = "https://raw.githubusercontent.com/o/r/main/x.csv",
                source_version = "1.0", latest = "2026.08")
  old <- function(url, record) {
    list(id = "abc", version = "abc", date = "2022-05-23", url = "u")
  }
  res <- check_enrichment_source_version(entry, probe = old)
  expect_false(res$outdated)
  expect_match(res$note, "predates the 2026.08 build")

  # Published after the build month began: the build may have read an older
  # version, so nothing is inferred.
  new <- function(url, record) {
    list(id = "abc", version = "abc", date = "2026-08-20", url = "u")
  }
  res <- check_enrichment_source_version(entry, probe = new)
  expect_true(is.na(res$outdated))
  expect_match(res$note, "no upstream identity recorded")
})

test_that("a frozen snapshot is skipped without reaching the network", {
  entry <- list(
    source_url = paste0("https://github.com/gcol33/taxifydb/releases/download/",
                        "crawl-snapshots-2026.07/italic.jsonl"),
    source_version = "2026.07")
  probe <- function(url, record) stop("the network must not be reached here")
  res <- check_enrichment_source_version(entry, probe = probe)
  expect_false(res$outdated)
  expect_match(res$note, "frozen snapshot")
})

test_that("the host record reaches the probe, source_record first", {
  seen <- NULL
  probe <- function(url, record) {
    seen <<- record
    NULL
  }
  entry <- list(source_url = "https://ndownloader.figshare.com/files/1",
                source_doi = "10.1890/paper",
                source_record = "10.6084/m9.figshare.2")
  check_enrichment_source_version(entry, probe = probe)
  expect_equal(seen, "10.6084/m9.figshare.2")

  entry$source_record <- NULL
  check_enrichment_source_version(entry, probe = probe)
  expect_equal(seen, "10.1890/paper")
})

test_that("every repository host class has its probe", {
  expect_equal(.upstream_probe_for(
    "https://pasta.lternet.edu/package/data/eml/edi/481/5/3a88bfdfefcfe6dcafb27afd3ce4e90c"),
    "check_edi_version")
  expect_equal(.upstream_probe_for(
    "https://knb.ecoinformatics.org/knb/d1/mn/v2/object/urn:uuid:e576e4b7"),
    "check_dataone_version")
  expect_equal(.upstream_probe_for(
    "https://borealisdata.ca/api/datasets/:persistentId?persistentId=doi:10.5683/SP3/0YFJED"),
    "check_dataverse_version")
  expect_equal(.upstream_probe_for("https://doi.org/10.15454/UU2FQT"),
               "check_dataverse_version")
  expect_equal(.upstream_probe_for("https://doi.org/10.1002/eap.70034"),
               "check_crossref_version")
  expect_equal(.upstream_probe_for("https://esapubs.org/archive/ecol/E096/202/"),
               "check_crossref_version")
  expect_equal(.upstream_probe_for(
    "https://esapubs.org/archive/ecol/E090/184/PanTHERIA_1-0_WR05_Aug2008.txt"),
    "check_last_modified")
  expect_equal(.upstream_probe_for(
    "http://web.archive.org/web/20231002005253id_/https://example.org/f.xlsx"),
    "check_wayback_version")
  expect_equal(.upstream_probe_for(
    "https://ipt.biodiversity.be/archive.do?r=arthropod-trait-dataset&v=1.1"),
    "check_ipt_version")
})

test_that("a multi-URL source needs a probe for every part", {
  covered <- paste("https://hosted-datasets.gbif.org/a.zip",
                   "https://files.opentreeoflife.org/ott/ott3.7.3/ott3.7.3.tgz",
                   sep = " ; ")
  expect_equal(.upstream_probe_for(covered),
               c("check_last_modified", "check_ott_version"))
  expect_null(.upstream_probe_for(
    paste("https://hosted-datasets.gbif.org/a.zip", "https://example.org/b",
          sep = " ; ")))
})

test_that("live and challenge-walled sources report why, without the network", {
  probe <- function(url, record) stop("the network must not be reached here")
  live <- check_enrichment_source_version(
    list(source_url = "https://bien.nceas.ucsb.edu", source_version = "2026.09"),
    probe = probe)
  expect_true(is.na(live$outdated))
  expect_match(live$note, "live database")

  walled <- check_enrichment_source_version(
    list(source_url = "https://www.sciencebase.gov/catalog/file/get/x?name=y.xls",
         source_version = "14.3"),
    probe = probe)
  expect_true(is.na(walled$outdated))
  expect_match(walled$note, "human-verification checkbox")
})

test_that("a multi-URL source joins its parts' identities", {
  local_mocked_bindings(
    check_last_modified = function(source_url, record = NULL) {
      list(id = sub("^.*/", "", source_url), version = "v",
           date = "2020-01-01", pinned = paste0("p-", sub("^.*/", "", source_url)),
           url = source_url)
    })
  res <- probe_upstream_identity(paste("https://hosted-datasets.gbif.org/a",
                                       "https://hosted-datasets.gbif.org/b",
                                       sep = " ; "))
  expect_equal(res$id, "a + b")
  expect_equal(res$pinned, "p-a + p-b")
  expect_equal(res$date, "2020-01-01")
})

test_that(".http_date reads an English stamp in any locale", {
  old <- Sys.getlocale("LC_TIME")
  on.exit(suppressWarnings(Sys.setlocale("LC_TIME", old)), add = TRUE)
  for (loc in c("C", "German", "de_DE.UTF-8")) {
    suppressWarnings(Sys.setlocale("LC_TIME", loc))
    expect_equal(.http_date("Wed, 13 May 2026 23:15:00 GMT"),
                 as.Date("2026-05-13"))
  }
  expect_true(is.na(.http_date("not a date")))
})
