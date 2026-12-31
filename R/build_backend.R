# Backend build dispatcher.
#
# Single entry point for `build_backend(name, ...)`. Routes to the
# backend-specific `build_<name>()` function. New backends register
# themselves by adding a case in `.backend_builders`.
#
# Two registries, because "buildable" and "is a taxonomic backbone" are not the
# same set. `.backend_builders` is the second: `list_backends()` returns exactly
# it, and enrichment name resolution (`build_all_name_lookups()`,
# `resolve_name_map()`) iterates it to build a per-backbone accepted-name lookup.
# Only sources carrying taxonomic names may sit there.

.backend_builders <- list(
  itis      = function(...) build_itis(...),
  ncbi      = function(...) build_ncbi(...),
  ott       = function(...) build_ott(...),
  worms     = function(...) build_worms(...),
  wfo       = function(...) build_wfo(...),
  col       = function(...) build_col(...),
  colxr     = function(...) build_colxr(...),
  gbif      = function(...) build_gbif(...),
  euromed   = function(...) build_euromed(...),
  fungorum  = function(...) build_fungorum(...),
  algaebase = function(...) build_algaebase(...),
  fishbase    = function(...) build_fishbase(...),
  sealifebase = function(...) build_sealifebase(...),
  reptiledb   = function(...) build_reptiledb(...),
  wcvp        = function(...) build_wcvp(...),
  lcvp        = function(...) build_lcvp(...),
  mdd         = function(...) build_mdd(...),
  avilist     = function(...) build_avilist(...),
  lpsn        = function(...) build_lpsn(...),
  eurosl      = function(...) build_eurosl(...)
)


# Reference geometry: published, versioned, byte-gated and downloaded exactly
# like a backbone, but carrying polygon vertices (code/geom/ring/seq/lon/lat)
# instead of names. Dispatchable through build_backend() so the build workflow
# can cut them by name like everything else -- until now they had an exported
# builder but no dispatch entry and no workflow, so they could only be produced
# by hand, which is why neither release carries the .meta sidecar its builder
# writes.
#
# Deliberately outside .backend_builders, and so outside list_backends(): a
# name lookup built from a vertex table has no names in it, and every enrichment
# resolved through that backbone would quietly lose its matches.
.geometry_builders <- list(
  wgsrpd = function(...) build_wgsrpd(...),
  meow   = function(...) build_meow(...)
)


# Syntaxon backbones: vegetation units under the phytosociological code
# (taxify matches them with `taxify(backbone = "evc")`). Published and
# downloaded like a taxon backbone, but outside .backend_builders for the
# same reason as the geometry: a name lookup built from vegetation units holds
# no taxon names, and enrichment resolution through it would match nothing.
.syntaxon_builders <- list(
  evc   = function(...) build_evc(...),
  vegcz = function(...) build_vegcz(...)
)


#' Every buildable artifact: taxon and syntaxon backbones, reference geometry
#' @noRd
.all_builders <- function() {
  c(.backend_builders, .syntaxon_builders, .geometry_builders)
}


#' Build a backbone from its source
#'
#' Downloads a taxonomic database from its provider, converts it to the columns
#' every taxify backbone shares, adds the matching keys and the accepted name of
#' each synonym, and writes a `.vtr` file with its indexes and a `.meta` file
#' naming the source release. `build_backend("itis")` and `build_itis()` do the
#' same.
#'
#' Most sources are large: a build downloads up to several GB and can take an
#' hour. taxify downloads the published builds, so a build from source is needed
#' only for a newer release or a changed one.
#'
#' @section Output directory:
#' `output_dir = NULL` writes to `<name>` under `getOption("taxifydb.output_dir")`.
#' Without that option the folder is in the session's temporary directory and is
#' deleted when R exits. Set `options(taxifydb.output_dir = "path")` to keep
#' builds.
#'
#' @section Sources:
#' * **General:** `build_col()` (Catalogue of Life), `build_colxr()` (its
#'   extended release), `build_gbif()` (Global Biodiversity Information
#'   Facility), `build_itis()` (Integrated Taxonomic Information System),
#'   `build_ncbi()` (NCBI Taxonomy), `build_ott()` (Open Tree of Life).
#' * **Plants:** `build_wfo()` (World Flora Online), `build_wcvp()` (World
#'   Checklist of Vascular Plants), `build_lcvp()` (Leipzig Catalogue of Vascular
#'   Plants), `build_euromed()` (Euro+Med PlantBase), `build_eurosl()` (EuroSL).
#' * **Animals:** `build_worms()` (World Register of Marine Species),
#'   `build_fishbase()`, `build_sealifebase()`, `build_reptiledb()` (Reptile
#'   Database), `build_mdd()` (Mammal Diversity Database), `build_avilist()`
#'   (AviList).
#' * **Fungi, algae and prokaryotes:** `build_fungorum()` (Species Fungorum),
#'   `build_algaebase()` (AlgaeBase), `build_lpsn()` (List of Prokaryotic names
#'   with Standing in Nomenclature).
#' * **Vegetation units:** `build_evc()` (EuroVegChecklist), `build_vegcz()`
#'   (Czech vegetation classification).
#' * **Region polygons:** `build_wgsrpd()` (World Geographical Scheme for
#'   Recording Plant Distributions, level 3), `build_meow()` (Marine Ecoregions of
#'   the World). These hold one row per polygon vertex and no names.
#'
#' `build_col()` and `build_worms()` also write a `<name>_species_profile.vtr`
#' with the extinct and habitat flags of the source.
#'
#' @param name Character. One of [list_backends()] or [list_geometry()], or
#'   `"evc"` or `"vegcz"`.
#' @param output_dir Character or `NULL`. Directory to write to, see *Output
#'   directory*.
#' @param version Character or `NULL`. Version recorded for the build. `NULL`
#'   takes the release the source reports, or the release the builder is pinned
#'   to.
#' @param verbose Logical. Print progress messages.
#' @param gbif_path,col_path Character or `NULL`. The `gbif` and `col` `.vtr`
#'   files the extended Catalogue of Life takes its GBIF keys and publication
#'   references from. `NULL` uses the published builds, and an earlier build in
#'   the output directory when there is none.
#' @param manifest_path Character or `NULL`. A `manifest.json` naming the
#'   published builds. `NULL` reads `getOption("taxifydb.manifest")`, or the
#'   manifest of the taxifydb repository when that option is not set.
#' @param local_dir Character or `NULL`. Directory holding a copy of the source
#'   snapshot, read in place of the download.
#' @param source_path Character or `NULL`. A GeoJSON file, read in place of the
#'   download.
#' @return Path of the `.vtr` file, invisibly.
#' @seealso [build_enrichment()] for trait and status datasets.
#' @examples
#' # Build region polygons from a local GeoJSON file
#' geojson <- tempfile(fileext = ".geojson")
#' writeLines(paste0(
#'   '{"type": "FeatureCollection", "features": [{"type": "Feature",',
#'   '"properties": {"ECO_CODE": 20164}, "geometry": {"type": "Polygon",',
#'   '"coordinates": [[[0, 50], [10, 50], [10, 60], [0, 60], [0, 50]]]}}]}'
#' ), geojson)
#' path <- build_meow(source_path = geojson, output_dir = tempfile("meow_"))
#' vectra::collect(vectra::tbl(path))
#'
#' \dontrun{
#' # downloads the full source from its provider
#' build_backend("itis")
#' }
#' @export
build_backend <- function(name, output_dir = NULL, version = NULL,
                          verbose = TRUE) {
  builders <- .all_builders()
  if (!name %in% names(builders)) {
    stop(sprintf("Unknown backend: '%s'. Available: %s",
                 name, paste(names(builders), collapse = ", ")),
         call. = FALSE)
  }

  if (is.null(output_dir)) {
    output_dir <- .output_dir(name)
  }

  builders[[name]](output_dir = output_dir, version = version,
                   verbose = verbose)
}


#' List available backend builders
#'
#' The taxonomic backbones. The names of an enrichment are resolved against
#' all of them. [build_backend()] also builds region polygons
#' ([list_geometry()]) and two vegetation classifications (`"evc"`, `"vegcz"`).
#'
#' @return Character vector of backend identifiers.
#' @examples
#' list_backends()
#' @export
list_backends <- function() {
  names(.backend_builders)
}


#' List available reference-geometry builders
#'
#' Boundary polygons taxify reads for the `region=` / `coords=` constraint.
#' Published and versioned like a backbone, but they carry no taxonomic names.
#'
#' @return Character vector of geometry identifiers.
#' @examples
#' list_geometry()
#' @export
list_geometry <- function() {
  names(.geometry_builders)
}
