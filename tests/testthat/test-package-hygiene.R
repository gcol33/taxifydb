# Static properties of the package source that `R CMD check` reports on.

source_root <- function() {
  up <- normalizePath(testthat::test_path("..", ".."), winslash = "/",
                      mustWork = FALSE)
  candidates <- c(up, file.path(up, "00_pkg_src", "taxifydb"))
  has <- function(sub, pattern) {
    vapply(file.path(candidates, sub), function(d) {
      length(list.files(d, pattern = pattern)) > 0L
    }, logical(1L))
  }
  ok <- file.exists(file.path(candidates, "DESCRIPTION")) &
    has("R", "[.][Rr]$") & has("man", "[.]Rd$")
  if (any(ok)) candidates[ok][1L] else NULL
}

skip_without_source <- function() {
  if (is.null(source_root())) testthat::skip("package source not available")
}

source_tokens <- function() {
  files <- list.files(file.path(source_root(), "R"), pattern = "[.][Rr]$",
                      full.names = TRUE)
  do.call(rbind, lapply(files, function(f) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
    pd <- pd[pd$terminal, c("line1", "token", "text")]
    pd$file <- rep(basename(f), nrow(pd))
    pd
  }))
}

declared_packages <- function() {
  desc <- read.dcf(file.path(source_root(), "DESCRIPTION"),
                   fields = c("Depends", "Imports", "Suggests", "LinkingTo"))
  deps <- unlist(strsplit(desc[!is.na(desc)], ","))
  deps <- trimws(sub("\\(.*$", "", deps))
  setdiff(deps[nzchar(deps)], "R")
}

base_packages <- function() {
  rownames(utils::installed.packages(priority = "base"))
}

test_that("R code is ASCII outside comments", {
  skip_without_source()
  tok <- source_tokens()
  code <- tok[tok$token != "COMMENT", ]
  bad <- code[grepl("[^\\x01-\\x7f]", code$text, perl = TRUE), ]
  expect_identical(sprintf("%s:%d", bad$file, bad$line1), character(0))
})

test_that("every package named in the code is declared in DESCRIPTION", {
  skip_without_source()
  tok <- source_tokens()
  used <- unique(tok$text[tok$token == "SYMBOL_PACKAGE"])
  expect_identical(
    setdiff(used, c(declared_packages(), base_packages(), "taxifydb")),
    character(0)
  )
})

test_that("every package an enrichment requires is declared in DESCRIPTION", {
  skip_without_source()
  required <- unique(unlist(lapply(taxifydb:::.enrichment_build_registry,
                                   function(reg) reg$requires)))
  expect_identical(setdiff(required, declared_packages()), character(0))
})

test_that("every pkg::name the code calls is exported by pkg", {
  skip_without_source()
  tok <- source_tokens()
  at <- which(tok$token == "NS_GET")
  at <- at[tok$token[at - 1L] == "SYMBOL_PACKAGE"]
  ref <- unique(data.frame(pkg = tok$text[at - 1L], name = tok$text[at + 1L],
                           stringsAsFactors = FALSE))
  ref <- ref[vapply(ref$pkg, requireNamespace, logical(1L), quietly = TRUE), ]
  exported <- mapply(function(pkg, name) {
    name <- gsub("^`|`$", "", name)
    name %in% getNamespaceExports(pkg) ||
      name %in% utils::data(package = pkg)$results[, "Item"]
  }, ref$pkg, ref$name)
  expect_identical(paste0(ref$pkg, "::", ref$name)[!exported], character(0))
})

test_that("no function reads a variable that is bound nowhere", {
  skip_without_source()
  skip_if_not_installed("codetools")
  notes <- character(0)
  codetools::checkUsageEnv(
    asNamespace("taxifydb"), all = FALSE, suppressLocalUnused = TRUE,
    skipWith = TRUE,
    report = function(m) notes <<- c(notes, m)
  )
  notes <- grep("no visible binding for global variable", notes, value = TRUE)
  variable <- sub(" .*$", "", sub("^.*global variable ", "", notes,
                                  useBytes = TRUE), useBytes = TRUE)
  variable <- gsub("[^A-Za-z0-9._]", "", variable, useBytes = TRUE)
  declared <- utils::globalVariables(package = "taxifydb")
  expect_identical(unique(variable[!variable %in% declared]), character(0))
})

test_that("every help-page link has a target", {
  skip_without_source()
  rd <- tools::Rd_db(dir = source_root())
  aliases <- unlist(lapply(rd, function(page) {
    vapply(page[vapply(page, attr, "", "Rd_tag") == "\\alias"],
           function(a) as.character(a[[1L]]), "")
  }))
  targets <- function(x) {
    if (!is.list(x)) return(character(0))
    own <- if (identical(attr(x, "Rd_tag"), "\\link")) {
      opt <- attr(x, "Rd_option")
      if (is.null(opt)) {
        paste(unlist(x), collapse = "")
      } else if (startsWith(opt, "=")) {
        substring(opt, 2L)
      } else {
        character(0)
      }
    }
    c(own, unlist(lapply(x, targets)))
  }
  linked <- unique(unlist(lapply(rd, targets)))
  expect_identical(setdiff(linked, aliases), character(0))
})
