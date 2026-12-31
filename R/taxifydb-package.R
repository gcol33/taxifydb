#' taxifydb: Build Backbones and Trait Tables for 'taxify'
#'
#' Builds the files the [taxify](https://github.com/gcol33/taxify) package
#' matches species names against. Each builder downloads a source from its
#' provider, converts it to a shared column layout and writes a `.vtr` file.
#'
#' * [build_backend()] builds a taxonomic backbone; [list_backends()] and
#'   [list_geometry()] list what it can build.
#' * [build_enrichment()] builds a trait, status or distribution dataset;
#'   [list_enrichments()] lists them.
#' * [build_all_name_lookups()] builds the tables that resolve the names of a
#'   dataset across backbones, and [build_register()] the genus register.
#'
#' @section Options:
#' * `taxifydb.output_dir`: directory builds are written to. By default a folder
#'   in the session's temporary directory.
#' * `taxifydb.manifest`: path of a `manifest.json` naming the published builds.
#'   By default the manifest of the taxifydb repository is read.
#' * `taxifydb.fetch_helper`: a function `helper(mode, args, dest)` that
#'   downloads the few files whose hosts serve web browsers only. Without it such
#'   a build stops and names the page to download the file from.
#'
#' @keywords internal
"_PACKAGE"
