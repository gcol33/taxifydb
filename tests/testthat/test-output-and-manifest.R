# Where a build writes, which manifest it reads, and what it downloads.

one_ecoregion <- function() {
  f <- withr::local_tempfile(fileext = ".geojson",
                             .local_envir = parent.frame())
  writeLines(paste0(
    '{"type": "FeatureCollection", "features": [{"type": "Feature",',
    '"properties": {"ECO_CODE": 20164}, "geometry": {"type": "Polygon",',
    '"coordinates": [[[0, 50], [10, 50], [10, 60], [0, 60], [0, 50]]]}}]}'
  ), f)
  f
}

test_that("a build without output_dir goes to output/", {
  src <- one_ecoregion()
  withr::local_dir(withr::local_tempdir())
  withr::local_options(taxifydb.output_dir = NULL)
  path <- build_meow(source_path = src, verbose = FALSE)
  expect_identical(path, file.path("output", "meow", "meow.vtr"))
  expect_true(file.exists(path))
})

test_that("taxifydb.output_dir sets the directory of every build", {
  out <- withr::local_tempdir()
  withr::local_options(taxifydb.output_dir = out)
  path <- build_meow(source_path = one_ecoregion(), verbose = FALSE)
  expect_identical(path, file.path(out, "meow", "meow.vtr"))
  expect_equal(nrow(vectra::collect(vectra::tbl(path))), 5L)
})

test_that("a manifest is read from the argument, then from the option", {
  a <- withr::local_tempfile(fileext = ".json")
  b <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(list(backends = list(a = 1)), a, auto_unbox = TRUE)
  jsonlite::write_json(list(backends = list(b = 1)), b, auto_unbox = TRUE)
  withr::local_options(taxifydb.manifest = b)
  expect_named(.read_manifest(a)$backends, "a")
  expect_named(.read_manifest()$backends, "b")
  expect_identical(.read_manifest(tempfile()), list(backends = list()))
})

test_that("build_register() downloads only when asked", {
  out <- withr::local_tempdir()
  withr::local_options(taxifydb.output_dir = out)
  local_mocked_bindings(
    .read_manifest = function(...) stop("the manifest was read"),
    download_curl_file = function(...) stop("a file was fetched")
  )
  expect_error(build_register(verbose = FALSE), "download = TRUE")
  expect_error(build_register(verbose = FALSE, download = TRUE),
               "the manifest was read")
  expect_false(formals(build_register)$download)
})

test_that("a local crawl is read from crawls/ in the working directory", {
  withr::local_dir(withr::local_tempdir())
  expect_null(.local_crawl("evc", "a.tsv"))
  dir.create("crawls/evc", recursive = TRUE)
  file.create("crawls/evc/a.tsv")
  expect_identical(.local_crawl("evc", "a.tsv", verbose = FALSE),
                   "crawls/evc/a.tsv")
  expect_null(.local_crawl("evc", c("a.tsv", "b.tsv")))
  expect_error(.local_crawl("evc", "b.tsv", local_dir = "crawls/evc"),
               "crawls/evc/b.tsv")
})
