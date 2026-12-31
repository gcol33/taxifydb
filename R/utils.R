# Internal helpers shared across modules.

#' Null-coalescing operator
#'
#' Returns `x` unless it is `NULL`, in which case it returns `y`.
#' Defined locally so the package does not need to import rlang just for this.
#'
#' @noRd
`%||%` <- function(x, y) if (is.null(x)) y else x


#' Test whether a value would serialize to `null` or empty object
#'
#' A field is empty when `jsonlite::toJSON(auto_unbox = TRUE)` would render
#' it as `null` or `{}`: `NULL`, a zero-length atomic vector or list, a
#' length-one `NA`, or an empty / whitespace-only string.
#'
#' @param v Any value.
#' @return `TRUE` if the value is empty for serialization purposes.
#' @noRd
is_empty_field <- function(v) {
  if (is.null(v)) return(TRUE)
  if (is.list(v)) return(length(v) == 0L)
  if (length(v) == 0L) return(TRUE)
  if (length(v) == 1L) {
    if (is.na(v)) return(TRUE)
    if (is.character(v) && !nzchar(trimws(v))) return(TRUE)
  }
  FALSE
}


#' Drop absent or empty fields from a named list before serialization
#'
#' Removes elements that would serialize to `null` or an empty object `{}`
#' under `jsonlite::write_json(auto_unbox = TRUE)`. Named lists are compacted
#' recursively and dropped when they become empty, so a nested block such as a
#' citation with an absent `doi` loses that field entirely rather than emitting
#' `"doi": {}`. Unnamed lists (JSON arrays) and non-empty atomic vectors pass
#' through unchanged.
#'
#' @param x A named list.
#' @return The list with empty fields removed.
#' @noRd
drop_empty_fields <- function(x) {
  if (!is.list(x) || is.null(names(x))) return(x)
  out <- list()
  for (nm in names(x)) {
    v <- x[[nm]]
    if (is.list(v) && !is.null(names(v))) v <- drop_empty_fields(v)
    if (is_empty_field(v)) next
    out[[nm]] <- v
  }
  out
}


#' Write JSON with newline line endings on every platform
#'
#' `jsonlite::write_json()` writes through a text connection, so a file written
#' on Windows ends every line CRLF where the same file written by CI ends LF.
#' `manifest.json` is committed, and the backbones too large for the hosted
#' runner are published by hand from Windows, so writing it there rewrote all
#' 5,800 of its lines and buried the one entry that had changed. Serializing to
#' a string and writing it through a binary connection leaves the endings alone.
#'
#' @param x The value to serialize.
#' @param path Character. Destination file.
#' @param ... Passed to [jsonlite::toJSON()].
#' @return `path`, invisibly.
#' @noRd
write_json_lf <- function(x, path, ...) {
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(enc2utf8(as.character(jsonlite::toJSON(x, ...))), con,
             useBytes = TRUE)
  invisible(path)
}


#' Strip a trailing authorship string from a scientific name
#'
#' Produces the canonical name by removing `authorship` from the end of
#' `sci_name`. The authorship is removed only when `sci_name` actually ends
#' with it; sources occasionally carry a `scientificNameAuthorship` that is
#' not a literal suffix of `scientificName`, in which case a length-based
#' truncation would cut the name at an arbitrary position. A degenerate
#' result (empty, or shorter than three characters with no internal space)
#' falls back to the original `sci_name`.
#'
#' @param sci_name Character vector of scientific names (with authorship).
#' @param authorship Character vector of authorship strings, same length.
#' @return Character vector of canonical names.
#' @noRd
strip_authorship <- function(sci_name, authorship) {
  canonical <- sci_name
  has_both <- !is.na(sci_name) & !is.na(authorship) & nzchar(authorship)
  if (any(has_both)) {
    sn <- sci_name[has_both]
    au <- authorship[has_both]
    suffix_match <- endsWith(sn, au)
    if (any(suffix_match)) {
      sn_match <- sn[suffix_match]
      au_match <- au[suffix_match]
      stripped <- trimws(substr(sn_match, 1L,
                                nchar(sn_match) - nchar(au_match)))
      degenerate <- !nzchar(stripped) |
        (nchar(stripped) < 3L & !grepl(" ", stripped))
      stripped[degenerate] <- sn_match[degenerate]
      canonical[has_both][suffix_match] <- stripped
    }
  }
  canonical
}


#' Manifest block for an enrichment's reference table
#'
#' `url` names the rolling asset and `content_url` the immutable copy
#' [publish_enrichment_release()] uploads under the table's content id.
#' @param refs The `references` block of a build's `meta.json`, or `NULL`.
#' @param base_url The release download URL the enrichment's `.vtr` lives under.
#' @return A list, or `NULL` when the build has no reference table.
#' @noRd
.references_manifest_block <- function(refs, base_url) {
  if (is.null(refs) || is.null(refs$file)) return(NULL)
  stem <- tools::file_path_sans_ext(refs$file)
  list(
    url         = sprintf("%s/%s", base_url, .published_asset_name(refs$file)),
    content_id  = refs$content_id,
    content_url = sprintf("%s/%s-%s.vtr", base_url, stem, refs$content_id),
    nrow        = refs$nrow
  )
}


# The store format every published asset is written in, carried in its asset
# name. A release tag names the data (`<backbone>-<version>`), not its
# encoding, so a store re-published in a newer format keeps its tag; the
# format goes into the asset name instead, and the asset an older manifest
# points at stays in place for installs whose vectra cannot read the newer
# format. "tdcf" is tdc's 'TDCF' container, written by vectra >= 0.14.0.
.published_format <- "tdcf"


#' Release asset name of a published file
#'
#' `wfo.vtr` -> `wfo.tdcf.vtr`, `wfo.xdelta` -> `wfo.tdcf.xdelta`. The local
#' file keeps its plain name; only the release asset carries the format.
#' Content-addressed copies (`<name>-<content_id>.vtr`) do not: the content id
#' already names the bytes.
#' @noRd
.published_asset_name <- function(file) {
  sub("(\\.[A-Za-z0-9]+)$", paste0(".", .published_format, "\\1"),
      basename(file))
}


#' Directory a build writes into
#'
#' Builds go under `getOption("taxifydb.output_dir")`, by default `output`
#' in the working directory. The register and COL XR builds look for
#' earlier backbone builds in the same place.
#'
#' @param ... Path components below the output directory.
#' @return Character path.
#' @noRd
.output_dir <- function(...) {
  file.path(getOption("taxifydb.output_dir", "output"), ...)
}


.published_manifest_url <-
  "https://raw.githubusercontent.com/gcol33/taxifydb/main/manifest/manifest.json"


#' Read the manifest of published builds
#'
#' @param path Character or NULL. A manifest file; one that does not exist reads
#'   as a manifest with no entries. `NULL` reads
#'   `getOption("taxifydb.manifest")`, or the published manifest when the option
#'   is not set.
#' @return The parsed manifest.
#' @noRd
.read_manifest <- function(path = NULL) {
  path <- path %||% getOption("taxifydb.manifest")
  if (is.null(path)) {
    path <- tempfile("manifest_", fileext = ".json")
    on.exit(unlink(path), add = TRUE)
    tryCatch(
      curl::curl_download(.published_manifest_url, path, quiet = TRUE),
      error = function(e) {
        stop("Cannot read the list of published builds at ",
             .published_manifest_url, ": ", conditionMessage(e), call. = FALSE)
      }
    )
  }
  if (!file.exists(path)) return(list(backends = list()))
  jsonlite::read_json(path, simplifyVector = FALSE)
}


#' Files of a crawl snapshot on this machine
#'
#' The crawlers in `inst/py/crawlers` write to `crawls/<name>` in the working
#' directory, and a build looks there before it downloads the published snapshot.
#'
#' @param name Character. Backbone name, the folder below `crawls`.
#' @param assets Character vector. File names of the snapshot.
#' @param local_dir Character or NULL. Directory to read instead of
#'   `crawls/<name>`; it must hold every file.
#' @param verbose Logical.
#' @return Character vector of paths in the order of `assets`, or `NULL` when
#'   `crawls/<name>` does not hold the snapshot.
#' @noRd
.local_crawl <- function(name, assets, local_dir = NULL, verbose = TRUE) {
  dir <- local_dir %||% file.path("crawls", name)
  paths <- file.path(dir, assets)
  absent <- paths[!file.exists(paths)]
  if (length(absent)) {
    if (is.null(local_dir)) return(NULL)
    stop("Snapshot files not found: ", paste(absent, collapse = ", "),
         call. = FALSE)
  }
  if (verbose) message("Using local ", name, " snapshot: ", dir)
  paths
}
