# Where a build writes, which manifest it reads, and the sources that need a
# download helper.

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

test_that("a build without output_dir leaves the working directory alone", {
  src <- one_ecoregion()
  wd <- withr::local_tempdir()
  withr::local_dir(wd)
  withr::local_options(taxifydb.output_dir = NULL)
  path <- build_meow(source_path = src, verbose = FALSE)
  withr::defer(unlink(dirname(path), recursive = TRUE))
  expect_identical(list.files(wd, all.files = TRUE, no.. = TRUE), character(0))
  expect_identical(normalizePath(dirname(path)),
                   normalizePath(file.path(tempdir(), "taxifydb", "meow")))
})

test_that("taxifydb.output_dir sets the directory of every build", {
  out <- withr::local_tempdir()
  withr::local_options(taxifydb.output_dir = out)
  path <- build_meow(source_path = one_ecoregion(), verbose = FALSE)
  expect_identical(path, file.path(out, "meow", "meow.vtr"))
  expect_equal(nrow(vectra::collect(vectra::tbl(path))), 5L)
})

test_that("no exported builder defaults to a path in the working directory", {
  builders <- grep("^build_", getNamespaceExports("taxifydb"), value = TRUE)
  for (b in builders) {
    f <- formals(getExportedValue("taxifydb", b))
    for (a in intersect(c("output_dir", "manifest_path"), names(f))) {
      expect_null(f[[a]], info = paste(b, a))
    }
  }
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

test_that("a source for browsers names the page and the file to save", {
  dest <- withr::local_tempdir()
  withr::local_options(taxifydb.fetch_helper = NULL)
  get_file <- function() {
    download_wiley_supplement("https://example.org/article", "10.1/x", "s.zip",
                              dest, "data.zip")
  }
  expect_error(get_file(), "https://example.org/article")
  expect_error(get_file(), "data.zip", fixed = TRUE)

  writeLines(strrep("x", 200), file.path(dest, "data.zip"))
  expect_identical(get_file(), file.path(dest, "data.zip"))
})

test_that("a configured helper receives the request and writes the file", {
  dest <- withr::local_tempdir()
  seen <- NULL
  withr::local_options(taxifydb.fetch_helper = function(mode, args, dest) {
    seen <<- c(mode, args)
    writeLines(strrep("x", 2000), dest)
  })
  path <- harvest_ckan_datastore("https://example.org/api", "id1", dest,
                                 "records.jsonl")
  expect_identical(seen, c("ckan", "https://example.org/api", "id1"))
  expect_true(file.exists(path))

  withr::local_options(taxifydb.fetch_helper = function(mode, args, dest) NULL)
  expect_error(harvest_ckan_datastore("https://example.org/api", "id1", dest,
                                      "other.jsonl"), "Download failed")
})

test_that("a local snapshot directory must hold the snapshot", {
  expect_error(download_evc(local_dir = withr::local_tempdir()), "not found")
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
