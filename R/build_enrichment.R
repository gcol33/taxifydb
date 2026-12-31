# Enrichment build dispatcher.
#
# build_enrichment() drives one entry from the .enrichment_build_registry:
# download raw source, parse to data.frame, run resolve_enrichment_names()
# to expand across every taxonomic backbone, then write the indexed .vtr via
# build_enrichment_vtr().


#' List available enrichment builders
#'
#' @return Character vector of enrichment identifiers.
#' @examples
#' head(list_enrichments())
#' @export
list_enrichments <- function() {
  names(.enrichment_build_registry)
}


#' Build an enrichment `.vtr` from source
#'
#' Downloads the raw source for an enrichment, parses it via the registered
#' parser, expands names across the backbones of [list_backends()] via
#' `resolve_enrichment_names()`, and writes a `.vtr` plus `meta.json` sidecar
#' via `build_enrichment_vtr()`.
#'
#' @param name Character. Enrichment identifier. See `list_enrichments()`.
#' @param output_dir Character or `NULL`. Output directory. Default
#'   `enrichment/<name>` under `getOption("taxifydb.output_dir")`, which is a
#'   folder in the session's temporary directory when the option is not set.
#' @param version Character or `NULL`. Version override. If `NULL`, uses the
#'   registry's pinned version.
#' @param url Character or `NULL`. Custom source URL override. If supplied,
#'   the build version defaults to `format(Sys.Date(), "%Y.%m")` and
#'   `source_doi` is set to `NULL`.
#' @param resolve_names Logical. Run `resolve_enrichment_names()` before
#'   writing. Default `TRUE`.
#' @param strict_names Logical. Error when a backbone has no
#'   `name_lookup.vtr`, instead of expanding against a narrower set and
#'   warning. `FALSE` by default so a user building an enrichment locally
#'   against whatever they have installed still works; the asset-publishing
#'   pipeline sets `TRUE`, since a published asset must not be silently
#'   expanded against a partial backbone set.
#' @param verbose Logical. Default `TRUE`.
#' @return Path to the built `.vtr` file (invisibly).
#' @examples
#' \dontrun{
#' # downloads the dataset from its provider
#' build_enrichment("elton_traits")
#' }
#' @export
build_enrichment <- function(name, output_dir = NULL, version = NULL,
                             url = NULL, resolve_names = TRUE,
                             strict_names = FALSE,
                             verbose = TRUE) {
  reg <- .enrichment_build_registry[[name]]
  if (is.null(reg)) {
    available <- paste(names(.enrichment_build_registry), collapse = ", ")
    stop(sprintf("Unknown enrichment '%s'. Available: %s", name, available),
         call. = FALSE)
  }

  for (pkg in reg$requires) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(sprintf(
        paste0("Package '%s' is required to build enrichment '%s' from ",
               "source. Install with: install.packages('%s')"),
        pkg, name, pkg
      ), call. = FALSE)
    }
  }

  source_url <- url %||% reg$source_url
  if (verbose) {
    message(sprintf("Building enrichment '%s' from source...", name))
  }

  # What the host calls the version being downloaded, asked while the download
  # is being made rather than reconstructed later. A host with no probe, or one
  # that cannot be reached, records nothing and the freshness check falls back
  # to reporting the entry as uncheckable.
  source_record <- if (!is.null(url)) NULL else reg$source_record
  upstream <- probe_upstream_identity(
    source_url, source_record %||% (if (is.null(url)) reg$source_doi))
  upstream_id <- upstream$pinned %||% upstream$id
  if (verbose && !is.null(upstream_id)) {
    message(sprintf("  Upstream identity: %s", upstream_id))
  }

  dl_dir <- file.path(tempdir(), "taxifydb_enrichment_build", name)
  if (verbose) message("  Downloading source data...")
  source_path <- reg$download_fn(source_url, dl_dir)

  if (verbose) message("  Parsing...")
  df <- reg$parse_fn(source_path)

  if (!is.data.frame(df) || nrow(df) == 0L) {
    stop(sprintf("Parse function for '%s' returned no data.", name),
         call. = FALSE)
  }

  if (verbose) {
    message(sprintf("  Parsed %s rows.", format(nrow(df), big.mark = ",")))
  }

  # A parser that keeps per-value provenance attaches its reference table; name
  # resolution rebuilds the frame, so the table is held here and handed to the
  # writer.
  references <- attr(df, "references", exact = TRUE)
  prov_cols  <- if (is.null(references)) character(0) else .reference_cols(names(df))

  # A registry entry may set resolve_names = FALSE when its parser already
  # resolves to the accepted-name grain (e.g. host-breadth rollups), so the
  # pipeline must not resolve a second time.
  resolved_backbones <- NULL
  genus_grain <- identical(reg$name_col, "genus")
  reg_resolves <- if (is.null(reg$resolve_names)) TRUE else isTRUE(reg$resolve_names)
  if (isTRUE(resolve_names) && reg_resolves && "canonical_name" %in% names(df)) {
    if (verbose) message("  Resolving names against backbones...")
    group_cols <- if (!is.null(reg$group_col)) reg$group_col else NULL
    # A source whose names carry authorship (e.g. ITALIC's "Genus sp. Author")
    # cannot match the clean-binomial fast-path lookup key; such an entry sets
    # use_lookup = FALSE to take the authorship-aware taxify() resolution path.
    use_lookup <- if (is.null(reg$use_lookup)) TRUE else isTRUE(reg$use_lookup)
    df <- resolve_enrichment_names(df, group_cols = group_cols,
                                   verbose = verbose, use_lookup = use_lookup,
                                   strict = strict_names,
                                   reduce_fn = reg$reduce_fn %||%
                                     (if (length(prov_cols)) {
                                       .reducer_ignoring(.dedup_keep_richest,
                                                         prov_cols)
                                     }),
                                   grain = if (genus_grain) "genus" else "species",
                                   kingdom = reg$kingdom)
    resolved_backbones <- attr(df, "resolved_backbones", exact = TRUE)
  }

  # A genus-grain source carries genus names in `canonical_name`, but the
  # runtime joins such an enrichment on the `genus` column of a taxify result.
  if (genus_grain && "canonical_name" %in% names(df)) {
    df <- .genus_grain_key(df, name)
  }

  if (is.null(output_dir)) {
    output_dir <- .output_dir("enrichment", name)
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  vtr_path <- file.path(output_dir, paste0(name, ".vtr"))

  # Per-column provenance (BETSI-recovery assets): resolved from the final column
  # set, since name resolution may have reshaped rows but not trait columns.
  provenance <- if (is.function(reg$provenance_fn)) reg$provenance_fn(names(df)) else NULL

  build_enrichment_vtr(
    df, vtr_path,
    name          = name,
    version       = version %||%
                    (if (!is.null(url)) format(Sys.Date(), "%Y.%m") else reg$version),
    source_url    = source_url,
    source_doi    = if (!is.null(url)) NULL else reg$source_doi,
    source_record = source_record,
    upstream_id   = upstream_id,
    license       = reg$license,
    attribution   = reg$attribution,
    group_col     = reg$group_col,
    # Optional registry fields for the runtime manifest; sensible defaults when a
    # registry entry omits them (species-grain, frozen snapshot).
    species_col   = reg$species_col,
    static        = reg$static %||% TRUE,
    source_format = reg$source_format,
    provenance    = provenance,
    references    = references,
    resolved_backbones = resolved_backbones
  )

  if (verbose) {
    size_mb <- file.size(vtr_path) / 1048576
    message(sprintf(
      "  Built '%s' enrichment: %s rows, %.1f MB.",
      name, format(nrow(df), big.mark = ","), size_mb
    ))
  }

  invisible(vtr_path)
}


#' Build enrichment from source and return the raw data.frame
#'
#' Same as `build_enrichment()` but returns the parsed data.frame instead of
#' writing a `.vtr` file. Useful when the runtime needs the raw data in
#' memory (e.g. emergency fallback wired into `taxify`).
#'
#' @param name Character. Enrichment identifier.
#' @param verbose Logical. Default `TRUE`.
#' @return data.frame with `canonical_name` + trait columns.
#' @examples
#' \dontrun{
#' # downloads the dataset from its provider
#' traits <- enrichment_emergency_fallback("elton_traits")
#' }
#' @export
enrichment_emergency_fallback <- function(name, verbose = TRUE) {
  reg <- .enrichment_build_registry[[name]]
  if (is.null(reg)) {
    available <- paste(names(.enrichment_build_registry), collapse = ", ")
    stop(sprintf("Unknown enrichment '%s'. Available: %s", name, available),
         call. = FALSE)
  }

  for (pkg in reg$requires) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(sprintf(
        paste0("Package '%s' is required for enrichment '%s'. ",
               "Install with: install.packages('%s')"),
        pkg, name, pkg
      ), call. = FALSE)
    }
  }

  if (verbose) {
    warning(sprintf(
      paste0("Building enrichment '%s' in emergency fallback mode. ",
             "This returns a temporary in-memory data.frame, not a ",
             "persistent .vtr file. Run build_enrichment('%s') for a ",
             "permanent build."),
      name, name
    ), call. = FALSE, immediate. = TRUE)
  }

  dl_dir <- file.path(tempdir(), "taxifydb_enrichment_fallback", name)
  if (verbose) message(sprintf("Downloading '%s' source data...", name))
  source_path <- reg$download_fn(reg$source_url, dl_dir)

  if (verbose) message("Parsing...")
  df <- reg$parse_fn(source_path)
  if (identical(reg$name_col, "genus") && "canonical_name" %in% names(df)) {
    df <- .genus_grain_key(df, name)
  }
  # An entry's own reducer decides which source row a key keeps, here as in
  # the build, so the fallback reports the value the published asset would.
  if (is.function(reg$reduce_fn)) df <- reg$reduce_fn(df, reg$group_col)

  if (verbose) {
    message(sprintf(
      "Emergency fallback: %s rows for '%s'.",
      format(nrow(df), big.mark = ","), name
    ))
  }

  df
}


#' Check that an already-built enrichment matches its registry entry
#'
#' `TAXIFYDB_PUBLISH_RESUME=1` reuses whatever `.vtr` sits in an enrichment's
#' output directory instead of rebuilding it, which is what lets an interrupted
#' publish finish cheaply. It also means a `.vtr` left from an earlier source
#' release looks exactly like a current one: publishing it uploads stale data
#' and writes a manifest entry naming a source that build never read. The
#' `meta.json` sidecar records the URL and version the build actually used, so
#' that is what the registry is compared against.
#'
#' @param name Character. Enrichment name in the build registry.
#' @param vtr_path Character. Path to the built `.vtr`; its `meta.json` sidecar
#'   is read from the same directory.
#' @return `TRUE`, invisibly. Stops when the build and the registry disagree.
#' @noRd
assert_built_matches_registry <- function(name, vtr_path) {
  reg <- .enrichment_build_registry[[name]]
  if (is.null(reg)) {
    stop(sprintf("Unknown enrichment '%s'.", name), call. = FALSE)
  }

  meta_path <- file.path(dirname(vtr_path), "meta.json")
  if (!file.exists(meta_path)) {
    stop(sprintf(
      paste0("Cannot reuse the built '%s': no meta.json beside %s, so there is ",
             "nothing recording which source release it was built from."),
      name, basename(vtr_path)
    ), call. = FALSE)
  }
  meta <- jsonlite::fromJSON(meta_path, simplifyVector = TRUE)

  drift <- character(0)
  if (!identical(meta$source_url %||% NA_character_, reg$source_url)) {
    drift <- c(drift, sprintf("source_url built from %s, registry now names %s",
                              meta$source_url %||% "<none>", reg$source_url))
  }
  if (!is.null(reg$version) &&
      !identical(meta$version %||% NA_character_, reg$version)) {
    drift <- c(drift, sprintf("version built as %s, registry now names %s",
                              meta$version %||% "<none>", reg$version))
  }
  if (length(drift) > 0L) {
    stop(sprintf(
      paste0("Refusing to reuse the built '%s': it predates the current ",
             "registry entry (%s). Rebuild it, or clear %s, before publishing."),
      name, paste(drift, collapse = "; "), dirname(vtr_path)
    ), call. = FALSE)
  }

  invisible(TRUE)
}
