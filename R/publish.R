# Publish backbone releases to GitHub and update the manifest.


#' Copy files into a temp dir under their published asset names
#'
#' gh names an asset by the file's basename, so a file is uploaded under its
#' published name by staging it under that name first. A hard link is tried
#' before a copy, since a backbone runs to gigabytes.
#' @return Paths of the staged files.
#' @noRd
.stage_published <- function(paths) {
  if (!length(paths)) return(character(0L))
  dir <- tempfile("taxifydb_published_")
  dir.create(dir)
  dest <- file.path(dir, .published_asset_name(paths))
  for (i in seq_along(paths)) {
    linked <- suppressWarnings(file.link(paths[[i]], dest[[i]]))
    if (!linked && !file.copy(paths[[i]], dest[[i]], overwrite = TRUE)) {
      stop(sprintf("Could not stage %s for upload.", paths[[i]]), call. = FALSE)
    }
  }
  dest
}


#' Run the gh CLI
#'
#' Every release operation reaches `gh` through here, with [system2()]'s
#' `stdout`/`stderr` contract: `TRUE` captures the stream and carries a non-zero
#' exit status on the `"status"` attribute, `FALSE` discards it and returns the
#' exit status, `""` passes it through to the console.
#' @noRd
.gh <- function(args, stdout = "", stderr = "") {
  system2("gh", args, stdout = stdout, stderr = stderr)
}


#' Upload files to an existing release
#'
#' Each path is quoted because an asset path may contain spaces (a Windows user
#' directory does) and system2() does not quote its args: cmd-style quoting on
#' Windows (double quotes, understood by CreateProcess), sh-style elsewhere. gh
#' names each asset by the file's basename.
#' @noRd
.upload_assets <- function(tag, paths, repo, clobber,
                           label = "gh release upload") {
  quoted <- shQuote(
    paths,
    type = if (.Platform$OS.type == "windows") "cmd" else "sh"
  )
  out <- .gh(c("release", "upload", tag, quoted, "--repo", repo,
               if (clobber) "--clobber"),
             stdout = TRUE, stderr = TRUE)
  st <- attr(out, "status")
  if (length(out) > 0L) message(paste(out, collapse = "\n"))
  if (!is.null(st) && st != 0L) {
    stop(sprintf("%s failed for %s (exit %d)", label, tag, st), call. = FALSE)
  }
  invisible(paths)
}


#' Create a release unless it already exists
#'
#' A release is never deleted to be re-cut: deleting it drops every asset it
#' carries, including the content-addressed copies an earlier cut under the same
#' tag uploaded, which are the only remaining bytes behind the `content_id` that
#' cut recorded. An existing release is therefore reused and its assets are
#' replaced in place, which also lets a run that failed after creating an empty
#' release be re-run without manual cleanup.
#' @return `TRUE` when the release was created, `FALSE` when it already existed
#'   (invisibly).
#' @noRd
.ensure_release <- function(tag, title, notes, repo) {
  view_status <- suppressWarnings(.gh(
    c("release", "view", tag, "--repo", repo),
    stdout = FALSE, stderr = FALSE
  ))
  if (view_status == 0L) {
    message(sprintf("Release %s already exists -- uploading assets only.", tag))
    return(invisible(FALSE))
  }
  create_status <- .gh(c(
    "release", "create", tag,
    "--repo", repo,
    "--title", shQuote(title),
    "--notes", shQuote(notes)
  ))
  if (create_status != 0L) {
    stop(sprintf("gh release create failed for %s (exit %d)",
                 tag, create_status), call. = FALSE)
  }
  invisible(TRUE)
}


#' The artifacts one backbone build wrote into its output directory
#'
#' A backbone build writes everything it publishes into one directory under
#' names derived from the backbone: `<backend>.vtr`, an optional
#' `<backend>.xdelta` patch against the previous release, the `<backend>.meta`
#' provenance sidecar, and any `<backend>_<what>.vtr` sidecar asset (COL and
#' WoRMS both publish a species profile). The release upload and the manifest
#' update both read the set from here, so a release and the manifest entry
#' describing it name the same files.
#'
#' @param output_dir Character. The build's output directory.
#' @param backend Character. Backend identifier.
#' @return A list with `vtr` (path), `delta` and `meta` (path, or `NULL` when the
#'   build wrote none), `delta_from_content_id` (the content id of the build the
#'   patch was cut against, read from the `<backend>.xdelta.base` sidecar
#'   `create_delta()` writes, or `NULL`), `extras` (character vector of sidecar
#'   paths, possibly empty) and `version` (the version the build recorded in its
#'   `.meta`, or `NULL` when it recorded none).
#' @noRd
.backbone_artifacts <- function(output_dir, backend) {
  vtr <- file.path(output_dir, paste0(backend, ".vtr"))
  if (!file.exists(vtr)) {
    stop(sprintf("No .vtr found at %s. Build first.", vtr), call. = FALSE)
  }
  delta <- file.path(output_dir, paste0(backend, ".xdelta"))
  meta  <- file.path(output_dir, paste0(backend, ".meta"))
  vtrs  <- list.files(output_dir, pattern = "\\.vtr$")
  extras <- sort(vtrs[startsWith(vtrs, paste0(backend, "_"))])
  delta <- if (file.exists(delta)) delta else NULL
  list(
    vtr     = vtr,
    delta   = delta,
    delta_from_content_id = read_delta_base(delta),
    meta    = if (file.exists(meta)) meta else NULL,
    extras  = file.path(output_dir, extras),
    version = .meta_version(meta)
  )
}


#' The version a `.meta` sidecar records, or `NULL`
#' @noRd
.meta_version <- function(meta_path) {
  meta <- read_meta(meta_path)
  if (is.null(meta) || !"version" %in% names(meta) || !nzchar(meta[["version"]])) {
    return(NULL)
  }
  unname(meta[["version"]])
}


#' The release version of one built backbone
#'
#' The only place a publish reads its version from: the `.meta` the build wrote,
#' which names the source release the data came from. The release tag, the
#' manifest's `latest` and the version taxify stamps downstream all take it
#' from here.
#'
#' @param output_dir Character. The build's output directory.
#' @param backend Character. Backend identifier.
#' @return Character scalar.
#' @noRd
.backbone_release_version <- function(output_dir, backend) {
  version <- .backbone_artifacts(output_dir, backend)$version
  if (is.null(version)) {
    stop(sprintf("%s: no version recorded in %s. Build first.", backend,
                 file.path(output_dir, paste0(backend, ".meta"))), call. = FALSE)
  }
  check_release_version(version, backend)
}


#' Stop when a publish names a different version than its build recorded
#' @noRd
.check_version_matches_build <- function(version, vtr_path, backend_name) {
  meta_path <- paste0(tools::file_path_sans_ext(vtr_path), ".meta")
  recorded <- .meta_version(meta_path)
  if (!is.null(recorded) && !identical(recorded, version)) {
    stop(sprintf(paste0(
      "%s: publishing as version %s, but the build recorded version %s in %s. ",
      "A backbone is released under the source version its build wrote."),
      backend_name, version, recorded, meta_path), call. = FALSE)
  }
  invisible(version)
}


#' Names of the assets already attached to a release
#'
#' Empty when the release does not exist or carries no assets, so a caller can
#' treat "not yet published" and "published without this asset" alike.
#' @noRd
.release_asset_names <- function(tag, repo) {
  out <- suppressWarnings(.gh(
    c("release", "view", tag, "--repo", repo,
      "--json", "assets", "--jq", ".assets[].name"),
    stdout = TRUE, stderr = FALSE
  ))
  st <- attr(out, "status")
  if (!is.null(st) && st != 0L) return(character(0L))
  out[nzchar(out)]
}


#' Upload an immutable content-addressed copy of each built `.vtr`
#'
#' The rolling `<name>.vtr` an entry's `full_url` points at is a moving pointer:
#' a re-cut build overwrites it in place (`--clobber`), and GitHub keeps no
#' history of the bytes it replaced, so a release, lock or README that recorded
#' the old asset's `content_id` can no longer resolve it to bytes -- the whole
#' of taxifydb#47. Beside the rolling copy, each build's bytes are therefore also
#' uploaded once under `<name>-<content_id>.vtr`, a name that is the bytes and so
#' is never overwritten: a re-cut adds a new content-addressed asset rather than
#' destroying the one a prior build was pinned to, and every `content_id` ever
#' recorded stays fetchable from `<tag>/<name>-<content_id>.vtr`.
#'
#' `content_id` is `tools::md5sum()` of the `.vtr`, the same value
#' `build_enrichment_vtr()` and [update_manifest()] record, so a copy whose name
#' is already on the release carries identical bytes and is skipped. gh names an
#' asset by the file's basename, so each copy is staged under its
#' content-addressed name in a temp dir before upload.
#' @noRd
.upload_content_addressed <- function(tag, vtr_paths, repo) {
  existing <- .release_asset_names(tag, repo)
  staged <- file.path(tempdir(), "taxifydb_content_addressed", tag)
  dir.create(staged, showWarnings = FALSE, recursive = TRUE)

  copies <- character(0L)
  for (p in vtr_paths) {
    if (!file.exists(p)) next
    nm  <- tools::file_path_sans_ext(basename(p))
    cid <- unname(tools::md5sum(p))
    ca  <- sprintf("%s-%s.vtr", nm, cid)
    if (ca %in% existing) next
    dest <- file.path(staged, ca)
    if (!file.copy(p, dest, overwrite = TRUE)) {
      stop(sprintf("Could not stage content-addressed copy of %s", p),
           call. = FALSE)
    }
    copies <- c(copies, dest)
  }
  if (length(copies) == 0L) return(invisible(character(0L)))

  # No --clobber: a content-addressed name maps to fixed bytes, and any copy
  # already on the release was skipped above, so there is nothing to overwrite.
  .upload_assets(tag, copies, repo, clobber = FALSE,
                 label = "gh release upload (content-addressed)")
  invisible(basename(copies))
}


#' Keep the bytes of a rolling `.vtr` that has no content-addressed copy
#'
#' A release published before content-addressed copies existed carries only its
#' rolling `<name>.vtr`, and a tag published under the build-month scheme can
#' share its name with a source release (`wfo-2026.06` was a June build of WFO
#' 2024-12). Clobbering that asset would leave the bytes behind its recorded
#' `content_id` nowhere, so before a publish replaces it, the asset is fetched
#' and uploaded under its own content-addressed name. A release that already
#' carries a `<name>-<content_id>.vtr` needs nothing: every publish since those
#' copies were introduced uploaded one for the bytes it left in place.
#'
#' @param tag Character. Release tag.
#' @param vtr_path Character. The `.vtr` about to be uploaded; its basename is
#'   the rolling asset name.
#' @param repo Character. GitHub repo.
#' @return The preserved asset name, invisibly, or `character(0)`.
#' @noRd
.preserve_uncopied_rolling_vtr <- function(tag, vtr_path, repo) {
  existing <- .release_asset_names(tag, repo)
  rolling <- .published_asset_name(vtr_path)
  nm <- tools::file_path_sans_ext(basename(vtr_path))
  copied <- grepl(sprintf("^%s-[0-9a-f]{32}\\.vtr$", nm), existing)
  if (!rolling %in% existing || any(copied)) return(invisible(character(0L)))

  staged <- tempfile("taxifydb_preserve_")
  dir.create(staged, recursive = TRUE)
  on.exit(unlink(staged, recursive = TRUE), add = TRUE)

  message(sprintf("%s: %s has no content-addressed copy; preserving it first.",
                  tag, rolling))
  out <- .gh(c("release", "download", tag, "--repo", repo,
               "--pattern", rolling,
               "--dir", shQuote(staged,
                                type = if (.Platform$OS.type == "windows") "cmd" else "sh")),
             stdout = TRUE, stderr = TRUE)
  st <- attr(out, "status")
  old <- file.path(staged, rolling)
  if ((!is.null(st) && st != 0L) || !file.exists(old)) {
    stop(sprintf("Could not fetch %s from %s to preserve it before replacing it.",
                 rolling, tag), call. = FALSE)
  }
  ca <- file.path(staged, sprintf("%s-%s.vtr", nm, unname(tools::md5sum(old))))
  file.rename(old, ca)
  .upload_assets(tag, ca, repo, clobber = FALSE,
                 label = "gh release upload (preserve)")
  invisible(basename(ca))
}


#' Create a GitHub release and upload backbone artifacts
#'
#' Uses the `gh` CLI. Assumes `gh` is authenticated and on PATH.
#'
#' The release is created when missing and never deleted. Publishing again under
#' an existing tag replaces the rolling assets in place (`--clobber`) and adds
#' the new build's content-addressed copy beside those of earlier cuts, so every
#' `content_url` a manifest has recorded for the tag keeps resolving. A rolling
#' `.vtr` published before those copies existed is preserved under its own
#' content-addressed name before it is replaced.
#'
#' @param backend_name Character. Backend identifier.
#' @param version Character. The source release the build recorded in its
#'   `.meta`; a different value is an error.
#' @param vtr_path Character. Path to the main `.vtr` file.
#' @param delta_path Character or NULL. Path to the `.xdelta` file.
#' @param meta_path Character or NULL. Path to the `.meta` sidecar.
#' @param extras Character vector. Paths to additional sidecar artifacts
#'   (e.g., `col_species_profile.vtr`) that should be uploaded with the
#'   release and recorded in the manifest. Must exist on disk; basenames
#'   are used as the manifest entry names.
#' @param repo Character. GitHub repo (e.g., "gcol33/taxifydb").
#' @param notes Character. Release notes.
#' @return The release tag (invisibly).
#' @examples
#' \dontrun{
#' # needs the GitHub command line tool and write access to the repository
#' publish_release("itis", "2026.10", "output/itis/itis.vtr",
#'                 repo = "owner/repository")
#' }
#' @export
publish_release <- function(backend_name, version, vtr_path,
                            delta_path = NULL, meta_path = NULL,
                            extras = character(0L),
                            repo = "gcol33/taxifydb",
                            notes = NULL) {
  .check_version_matches_build(version, vtr_path, backend_name)
  tag <- sprintf("%s-%s", backend_name, version)

  if (is.null(notes)) {
    size_mb <- file.size(vtr_path) / 1048576
    notes <- sprintf(
      "%s backbone v%s\n\nBuilt: %s\nRows: %s\nSize: %.1f MB",
      toupper(backend_name), version, Sys.Date(),
      format(count_vtr_rows(vtr_path), big.mark = ","), size_mb
    )
  }

  .ensure_release(tag, sprintf("%s v%s", toupper(backend_name), version),
                  notes, repo)

  stores <- vtr_path
  if (!is.null(delta_path) && file.exists(delta_path)) {
    stores <- c(stores, delta_path)
  }
  if (length(extras) > 0L) {
    missing <- extras[!file.exists(extras)]
    if (length(missing) > 0L) {
      stop("Missing extras files: ", paste(missing, collapse = ", "),
           call. = FALSE)
    }
    stores <- c(stores, extras)
  }
  staged <- .stage_published(stores)
  on.exit(unlink(unique(dirname(staged)), recursive = TRUE), add = TRUE)
  artifacts <- staged
  if (!is.null(meta_path) && file.exists(meta_path)) {
    artifacts <- c(artifacts, meta_path)
  }

  .preserve_uncopied_rolling_vtr(tag, vtr_path, repo)
  .upload_assets(tag, artifacts, repo, clobber = TRUE)

  # Preserve this build's bytes under a content-addressed name so a later re-cut
  # of the same tag cannot make them unrecoverable (taxifydb#47).
  .upload_content_addressed(tag, vtr_path, repo)

  message(sprintf("Published release: %s (%d artifacts)",
                  tag, length(artifacts)))
  invisible(tag)
}


#' Publish enrichment `.vtr` files to the rolling enrichment release
#'
#' Every enrichment is published under one shared, rolling release tag
#' (`enrichment-<version>`), unlike backbones which get a tag each. The release
#' is therefore created only when missing and never deleted: assets are uploaded
#' with `--clobber`, which replaces only the same-named file and leaves every
#' other enrichment's `.vtr` in place. Deleting and recreating the tag (as the
#' per-backbone workflow does) would wipe all the other enrichments' assets.
#'
#' @param version Character. Rolling release version (the `enrichment-<version>`
#'   tag).
#' @param vtr_paths Character vector. Paths to the enrichment `.vtr` files to
#'   upload. Basenames become the release asset names.
#' @param repo Character. GitHub repo (e.g. "gcol33/taxifydb").
#' @param notes Character or NULL. Release notes, used only when the release is
#'   created for the first time.
#' @return The release tag (invisibly).
#' @examples
#' \dontrun{
#' # needs the GitHub command line tool and write access to the repository
#' publish_enrichment_release("2026.10", "output/enrichment/leda/leda.vtr",
#'                            repo = "owner/repository")
#' }
#' @export
publish_enrichment_release <- function(version, vtr_paths,
                                       repo = "gcol33/taxifydb",
                                       notes = NULL) {
  tag <- sprintf("enrichment-%s", version)
  vtr_paths <- .with_reference_tables(vtr_paths)

  missing <- vtr_paths[!file.exists(vtr_paths)]
  if (length(missing) > 0L) {
    stop("Missing enrichment .vtr files: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }

  if (is.null(notes)) {
    notes <- sprintf("Enrichment .vtr assets (rolling release %s)", version)
  }

  # The shared release is never deleted -- doing so would drop every other
  # enrichment's asset from the tag.
  .ensure_release(tag, sprintf("Enrichments %s", version), notes, repo)
  staged <- .stage_published(vtr_paths)
  on.exit(unlink(unique(dirname(staged)), recursive = TRUE), add = TRUE)
  .upload_assets(tag, staged, repo, clobber = TRUE)

  # Preserve each build's bytes under a content-addressed name so re-cutting one
  # enrichment under the shared rolling tag cannot make a prior build's bytes
  # unrecoverable (taxifydb#47).
  .upload_content_addressed(tag, vtr_paths, repo)

  message(sprintf("Published enrichment release: %s (%d asset%s)",
                  tag, length(vtr_paths),
                  if (length(vtr_paths) == 1L) "" else "s"))
  invisible(tag)
}


#' Add each enrichment's reference table to a set of upload paths
#'
#' An enrichment whose `meta.json` declares `references` ships a
#' `<name>_references.vtr` beside its `.vtr`; the provenance ids in the
#' enrichment are unreadable without it, so it is published with the enrichment
#' rather than left for the caller to remember.
#' @noRd
.with_reference_tables <- function(vtr_paths) {
  extra <- unlist(lapply(vtr_paths, function(p) {
    meta_path <- file.path(dirname(p), "meta.json")
    if (!file.exists(meta_path)) return(NULL)
    meta <- jsonlite::read_json(meta_path, simplifyVector = TRUE)
    if (!identical(meta$name, tools::file_path_sans_ext(basename(p)))) return(NULL)
    f <- meta$references$file
    if (is.null(f)) NULL else file.path(dirname(p), f)
  }), use.names = FALSE)
  unique(c(vtr_paths, extra))
}


#' Count rows in a .vtr file
#'
#' Read from the count the store keeps in its row-group index, so no row is
#' scanned and a store holding no rows counts as 0.
#'
#' @param vtr_path Character.
#' @return Integer, or a double for a store with more rows than an integer
#'   holds.
#' @noRd
count_vtr_rows <- function(vtr_path) {
  nrow(vectra::tbl(vtr_path))
}


#' Validate a provenance URL before it reaches the manifest
#'
#' `source_url` is the link a reader follows from a manifest entry back to the
#' original data, so a value with no resolvable host ships a dead link wearing
#' the look of real provenance. Every reachable host carries a dot inside it,
#' which is what separates a source from a stand-in. A field holding several
#' sources separated by `;` is checked piece by piece, and a value that is not
#' a URL at all (the register's `derived from: ...`) is left alone.
#'
#' @param url Character or NULL. The candidate `source_url`.
#' @param what Character. Entry name, used in the error message.
#' @return `url`, unchanged.
#' @noRd
check_source_url <- function(url, what) {
  if (is.null(url) || !nzchar(url)) return(url)

  parts <- trimws(strsplit(url, ";", fixed = TRUE)[[1L]])
  urls  <- parts[grepl("^https?://", parts)]
  hosts <- sub("[/?#].*$", "", sub("^https?://", "", urls))
  bad   <- urls[!grepl(".\\..", hosts)]

  if (length(bad) > 0L) {
    stop(sprintf("%s: source_url has no resolvable host: %s",
                 what, paste(bad, collapse = ", ")), call. = FALSE)
  }
  url
}


#' Update manifest.json after a successful backbone build
#'
#' `latest` is the release tag the download URL points at, and it is the source
#' release the build recorded in its `.meta` sidecar (WFO `2026.06`, OTT
#' `3.7.3`), so one field names both the download and the data.
#'
#' @param manifest_path Character. Path to manifest.json.
#' @param backend_name Character.
#' @param version Character. The source release the build recorded in its
#'   `.meta`; a different value is an error.
#' @param vtr_path Character.
#' @param delta_path Character or NULL.
#' @param delta_from Character or NULL. Previous version the delta is from.
#' @param delta_from_content_id Character or NULL. Content id (md5) of the exact
#'   build the delta was cut against, as `create_delta()` records it. The
#'   runtime applies the patch only to a local build with this id; a delta
#'   recorded without one is never applied, since a version label does not
#'   identify the bytes a patch needs.
#' @param extras Character vector or NULL. Paths to sidecar artifacts uploaded
#'   with the release. Recorded as `extras: [{name, url, size, sha256}]` in the
#'   manifest entry; the runtime downloader fetches each into the same
#'   versioned directory as the main `.vtr`. `NULL` (the default) leaves an
#'   existing `extras` block untouched, since a sidecar is published on its own
#'   release cadence and its recorded URL names the tag it came from, not this
#'   one. Pass `character(0)` to remove the block.
#' @param repo Character. GitHub repo for URL construction.
#' @param source_url Character or NULL. Original data source URL. When `NULL`
#'   (the default), it is read from the `url` field of the `.meta` sidecar that
#'   `build_vtr()` writes next to `vtr_path`, which is the backend's single
#'   source of truth for provenance.
#' @return The updated manifest (invisibly).
#' @examples
#' geojson <- tempfile(fileext = ".geojson")
#' writeLines(paste0(
#'   '{"type": "FeatureCollection", "features": [{"type": "Feature",',
#'   '"properties": {"ECO_CODE": 20164}, "geometry": {"type": "Polygon",',
#'   '"coordinates": [[[0, 50], [10, 50], [10, 60], [0, 60], [0, 50]]]}}]}'
#' ), geojson)
#' path <- build_meow(source_path = geojson, output_dir = tempfile("meow_"),
#'                    version = "2026.10")
#' manifest <- tempfile(fileext = ".json")
#' entry <- update_manifest(manifest, "meow", "2026.10", path)
#' entry$backends$meow$full_url
#' @export
update_manifest <- function(manifest_path, backend_name, version,
                            vtr_path, delta_path = NULL,
                            delta_from = NULL,
                            delta_from_content_id = NULL,
                            extras = NULL,
                            repo = "gcol33/taxifydb",
                            source_url = NULL) {
  .check_version_matches_build(version, vtr_path, backend_name)
  if (file.exists(manifest_path)) {
    manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
  } else {
    manifest <- list(schema_version = 2L, backends = list(),
                     enrichments = list())
  }

  if (is.null(manifest$schema_version)) {
    manifest <- list(
      schema_version = 2L,
      backends = manifest,
      enrichments = list()
    )
  }

  tag <- sprintf("%s-%s", backend_name, version)
  base_url <- sprintf(
    "https://github.com/%s/releases/download/%s", repo, tag
  )

  # Merge into the existing entry: preserve any fields we don't set
  # (e.g., citation blocks in taxify/inst/manifest_v3.json).
  entry <- manifest$backends[[backend_name]]
  if (is.null(entry)) entry <- list()

  entry$latest      <- version
  entry$full_url    <- sprintf("%s/%s", base_url,
                               .published_asset_name(paste0(backend_name, ".vtr")))
  entry$full_size   <- file.size(vtr_path)
  entry$full_sha256 <- sha256(vtr_path)
  # md5 of the .vtr; taxify's runtime uses this (base-R tools::md5sum) as the
  # content id for its same-tag-republish refresh gate on backbones.
  entry$content_id  <- unname(tools::md5sum(vtr_path))
  # The immutable copy publish_release() uploads beside the rolling .vtr, keyed
  # on that content_id. full_url is a moving pointer a re-cut overwrites in
  # place; this URL names the exact bytes, so a lock recording content_id can
  # resolve them back after the tag has moved on (taxifydb#47).
  entry$content_url <- sprintf("%s/%s-%s.vtr", base_url, backend_name,
                               entry$content_id)
  entry$nrow        <- count_vtr_rows(vtr_path)

  # The .meta sidecar build_vtr() writes next to every .vtr is the backend's
  # single source of truth for provenance: the URL the data was downloaded from
  # and the version the source calls itself. An explicit source_url argument
  # overrides the recorded one.
  meta <- read_build_meta(vtr_path)

  if (is.null(source_url) && !is.null(meta) &&
      "url" %in% names(meta) && nzchar(meta[["url"]])) {
    source_url <- meta[["url"]]
  }
  if (!is.null(source_url) && nzchar(source_url)) {
    entry$source_url <- check_source_url(source_url, backend_name)
  }

  # `latest` is the source release itself, so a separate `source_version` would
  # only repeat it. One written when tags carried the build month is removed
  # rather than left to disagree with the entry beside it.
  entry$source_version <- NULL

  # The date the source gives this release, which `latest` cannot carry: a
  # YYYY.MM version drops the day, a named release (3.7.3, 2025b) has no date,
  # and a frozen source (GBIF 2023-08-28) is years older than its tag reads.
  # A .meta written before the field existed leaves the recorded date in place.
  if (!is.null(meta) && "source_date" %in% names(meta) &&
      nzchar(meta[["source_date"]])) {
    entry$source_date <- unname(meta[["source_date"]])
  }

  if (!is.null(delta_path) && file.exists(delta_path)) {
    entry$delta_from <- delta_from
    entry$delta_from_content_id <- delta_from_content_id
    entry$delta_url  <- sprintf("%s/%s", base_url,
                                .published_asset_name(paste0(backend_name, ".xdelta")))
    entry$delta_size <- file.size(delta_path)
  } else {
    # Drop stale delta fields if a previous version had them
    entry$delta_from <- NULL
    entry$delta_from_content_id <- NULL
    entry$delta_url  <- NULL
    entry$delta_size <- NULL
  }

  # A stale delta is dropped above because its URL names this release's tag and
  # would 404 against it. A sidecar is the other way round: it records the tag
  # it was published under, so it survives a release that does not carry one.
  # The manifest is the only record of that URL, and rewriting the entry
  # without it is how a sidecar stops being downloaded at all.
  if (!is.null(extras)) {
    if (length(extras) > 0L) {
      missing <- extras[!file.exists(extras)]
      if (length(missing) > 0L) {
        stop("Missing extras files: ", paste(missing, collapse = ", "),
             call. = FALSE)
      }
      entry$extras <- lapply(extras, function(p) {
        name <- basename(p)
        list(
          name   = name,
          url    = sprintf("%s/%s", base_url, .published_asset_name(p)),
          size   = file.size(p),
          sha256 = sha256(p)
        )
      })
    } else {
      entry$extras <- NULL
    }
  }

  manifest$backends[[backend_name]] <- drop_empty_fields(entry)

  write_json_lf(manifest, manifest_path, pretty = TRUE, auto_unbox = TRUE)

  message(sprintf("Manifest updated: %s v%s", backend_name, version))
  invisible(manifest)
}


#' Update manifest.json enrichment entry from built meta.json
#'
#' Enrichment `.vtr` files are published under a single rolling release tag
#' (e.g. `enrichment-2026.06`) regardless of the dataset's own version. The
#' manifest entry therefore records two distinct versions: `latest` holds the
#' rolling release version (matching the `enrichment-<latest>` download tag)
#' while `source_version` holds the dataset's own version (from the meta
#' sidecar). Pass `release_version` to set the release tag explicitly; when
#' omitted it falls back to the dataset version (correct only when the two
#' happen to coincide).
#'
#' @param manifest_path Character. Path to manifest.json.
#' @param name Character. Enrichment identifier.
#' @param vtr_path Character. Path to the built .vtr file.
#' @param release_version Character or NULL. Rolling release version used in the
#'   download URL tag (`enrichment-<release_version>`). Defaults to the dataset
#'   version from the meta sidecar.
#' @param repo Character. GitHub repo for URL construction.
#' @param runtime Logical. When `TRUE`, also populate the runtime-only fields the
#'   taxify door needs (`trait_cols`, `species_col`, `static`, `source_format`,
#'   `citation`) from the meta sidecar, filling only fields the entry does not
#'   already carry so hand-curated values are preserved. Two fields are
#'   exceptions, both because the stored value describes the build or the
#'   source rather than merely accompanying it. `citation` is rewritten when the build has moved to
#'   a different `source_url` or `source_doi`, since the stored text names the
#'   source it was written for; a stored citation that already names the entry's
#'   `source_doi` is kept, as it names the same work the new URL serves.
#'   `trait_cols` is always taken from the build (`enrichment_trait_cols()`),
#'   since the runtime exposes whatever the `.vtr` carries. Used when
#'   writing
#'   taxify's `inst/manifest_v3.json`; left `FALSE` for this repo's lean build-side
#'   manifest. A new enrichment's runtime entry is then complete from the build
#'   alone, with no manual curation step.
#' @return The updated manifest (invisibly).
#' @examples
#' \dontrun{
#' path <- build_enrichment("elton_traits")
#' update_enrichment_manifest(tempfile(fileext = ".json"), "elton_traits",
#'                            path, release_version = "2026.10")
#' }
#' @export
update_enrichment_manifest <- function(manifest_path, name, vtr_path,
                                       release_version = NULL,
                                       repo = "gcol33/taxifydb",
                                       runtime = FALSE) {
  meta_path <- file.path(dirname(vtr_path), "meta.json")
  if (!file.exists(meta_path)) {
    stop(sprintf("No meta.json found at: %s", meta_path))
  }
  meta <- jsonlite::read_json(meta_path, simplifyVector = TRUE)

  if (file.exists(manifest_path)) {
    manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
  } else {
    manifest <- list(schema_version = 2L, backends = list(),
                     enrichments = list())
  }
  if (is.null(manifest$enrichments)) manifest$enrichments <- list()

  release_tag_version <- if (is.null(release_version)) {
    meta$version
  } else {
    release_version
  }
  tag <- sprintf("enrichment-%s", release_tag_version)
  base_url <- sprintf(
    "https://github.com/%s/releases/download/%s", repo, tag
  )

  entry <- manifest$enrichments[[name]]
  if (is.null(entry)) entry <- list()

  # `latest` is the rolling release version (the enrichment-<latest> tag the URL
  # points at); the dataset's own version is recorded separately in
  # `source_version`. taxify's runtime writes the downloaded meta$version from
  # `latest`, so the once-per-session freshness check (meta$version != latest)
  # only fires when a new release is cut -- keeping the two versions distinct.
  entry$latest         <- release_tag_version
  entry$source_version <- meta$version
  entry$full_url       <- sprintf("%s/%s", base_url,
                                  .published_asset_name(paste0(name, ".vtr")))
  entry$nrow           <- meta$nrow
  # md5 of the .vtr (from the build sidecar); taxify's runtime uses it to detect
  # a same-tag republish and refresh an otherwise version-locked enrichment cache
  # -- the enrichment analogue of what update_manifest() records for backbones.
  # content_url names the immutable copy publish_enrichment_release() uploads
  # beside the rolling .vtr under that content_id: full_url is a moving pointer a
  # re-cut overwrites in place, so a lock that recorded content_id resolves the
  # exact bytes through content_url even after the rolling asset has moved on
  # (taxifydb#47).
  if (!is.null(meta$content_id)) {
    entry$content_id  <- meta$content_id
    entry$content_url <- sprintf("%s/%s-%s.vtr", base_url, name,
                                 meta$content_id)
  }
  # Which backbones the cross-backbone name expansion reached. A build fact
  # like content_id, never curated text, so it is taken from the sidecar as it
  # stands: an entry that names fewer backbones than the current set is an
  # asset whose keys are narrower than the runtime can ask for (taxifydb#44).
  if (!is.null(meta$resolved_backbones)) {
    entry$resolved_backbones <- as.list(as.character(
      unlist(meta$resolved_backbones)))
  }
  # The reference table behind the build's `<col>_source` provenance columns,
  # published beside the .vtr. A build fact: a build without one clears it.
  entry$references <- .references_manifest_block(meta$references, base_url)

  # A citation names the source it was written for, so it cannot outlive a move
  # to a different one: ThermoFresh's runtime entry went on citing the record
  # deposited before peer review after the build had moved to the published one.
  # Curated text survives everything here except a change of source, which is
  # the one case where keeping it means publishing a citation to data nobody
  # read.
  # A citation that already names the DOI the entry cites still names the right
  # work, whatever URL this build read it from. A versioned deposit moves its
  # URL on every release -- GloNAF's Zenodo concept cut record 17105725 over
  # 13235357 while the data paper being cited stayed put -- and overwriting
  # there replaces curated text, often a structured block carrying authors,
  # journal and DOI, with the registry's one-line attribution.
  cited_doi <- if (is.list(entry$citation)) entry$citation$doi else NULL
  cites_same_work <- !is.null(cited_doi) &&
    identical(cited_doi, meta$source_doi %||% entry$source_doi %||% NULL)

  # A composite source (parts joined by .source_sep) keeps the works its
  # citation names while any part is unchanged: common_names re-pins its NCBI
  # archive every month, and its curated block cites the GBIF part.
  url_parts <- function(u) if (is.null(u)) character() else strsplit(u, .source_sep, fixed = TRUE)[[1]]
  url_moved <- if (is.null(entry$source_url) || is.null(meta$source_url)) {
    !identical(entry$source_url %||% NULL, meta$source_url)
  } else {
    !length(intersect(url_parts(entry$source_url), url_parts(meta$source_url)))
  }
  source_moved <- (url_moved ||
    !identical(entry$source_doi %||% NULL, meta$source_doi)) &&
    !cites_same_work

  if (!is.null(meta$source_url)) {
    entry$source_url <- check_source_url(meta$source_url, name)
  }
  if (!is.null(meta$source_doi)) entry$source_doi <- meta$source_doi
  if (!is.null(meta$source_record)) entry$source_record <- meta$source_record
  # The identity the source host gave the version this build read. The weekly
  # freshness check compares it against what the host offers now, which is the
  # only comparison that answers whether the enrichment has gone stale.
  if (!is.null(meta$upstream_id)) entry$upstream_id <- meta$upstream_id
  if (!is.null(meta$license))    entry$license    <- meta$license
  if (!is.null(meta$group_col))  entry$group_col  <- meta$group_col

  if (!is.null(meta$available_groups)) {
    entry$available_groups <- as.list(as.character(unlist(meta$available_groups)))
  }

  # Runtime-only fields (what the taxify door reads). Filled only when absent so
  # a hand-curated value in an existing entry is never overwritten; a brand-new
  # entry gets the complete set straight from the build. trait_cols come from the
  # built .vtr columns, citation from the registry attribution, and static
  # defaults to a frozen snapshot.
  if (isTRUE(runtime)) {
    # trait_cols describe the columns the runtime exposes, which it reads from
    # the .vtr schema, so the list is taken from the build every time. A list
    # carried forward drifts both ways: v4.0 of the first-record database
    # renamed every field and the entry went on naming thirteen columns the
    # .vtr no longer had, and FishBase gained seven length-weight columns the
    # entry never listed.
    if (!is.null(meta$trait_cols)) {
      entry$trait_cols <- as.list(as.character(unlist(meta$trait_cols)))
    }
    if (is.null(entry$species_col) && !is.null(meta$species_col) &&
        !is.na(meta$species_col)) {
      entry$species_col <- meta$species_col
    }
    if (is.null(entry$static) && !is.null(meta$static)) {
      entry$static <- isTRUE(meta$static)
    }
    if (is.null(entry$source_format) && !is.null(meta$source_format) &&
        !is.na(meta$source_format)) {
      entry$source_format <- meta$source_format
    }
    if (is.null(entry$citation) || source_moved) {
      cit <- if (!is.null(meta$citation)) meta$citation else meta$attribution
      if (!is_empty_field(cit)) entry$citation <- cit
    }
  }

  manifest$enrichments[[name]] <- drop_empty_fields(entry)

  write_json_lf(manifest, manifest_path, pretty = TRUE, auto_unbox = TRUE)

  message(sprintf("Manifest enrichment updated: %s v%s", name, meta$version))
  invisible(manifest)
}


#' Does a build warrant a release?
#'
#' Several backbones read a pinned or frozen source and rebuild to the same bytes
#' every time -- Euro+Med from a frozen snapshot release, GBIF from its last
#' backbone, LCVP from a tagged data release. Publishing those again would
#' re-upload a file every taxify user already holds. A build is therefore a
#' change when its bytes differ from the published asset, or when the manifest
#' records it under a different version than the source release the build names:
#' the second case re-releases identical bytes under the tag that says what they
#' are.
#'
#' Fails open: anything that cannot be determined -- no manifest, no entry for
#' this backbone, no recorded hash, a first-ever build -- counts as changed, so
#' an uncertain case still publishes.
#'
#' @param manifest_path Character. Path to `manifest.json`.
#' @param backend_name Character. Backend identifier.
#' @param vtr_path Character. Path to the freshly built `.vtr`.
#' @param version Character or `NULL`. The source release the build recorded;
#'   `NULL` compares bytes only.
#' @return Logical scalar. `TRUE` when a release is warranted.
#' @noRd
vtr_changed <- function(manifest_path, backend_name, vtr_path, version = NULL) {
  if (!file.exists(manifest_path) || !file.exists(vtr_path)) return(TRUE)

  entry <- tryCatch(
    jsonlite::read_json(manifest_path, simplifyVector = FALSE)$backends[[backend_name]],
    error = function(e) NULL
  )
  if (!is.null(version) && !identical(as.character(entry$latest %||% ""), version)) {
    return(TRUE)
  }
  published <- entry$full_sha256
  if (is.null(published) || !nzchar(published)) return(TRUE)

  !identical(as.character(published), sha256(vtr_path))
}
