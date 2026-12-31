# taxifydb — Build Pipeline (`taxifydb` package)

## CRAN shape of the package

- Exports are the 36 names taxify and users call: `build_*()`, `list_*()`,
  `enrichment_emergency_fallback()`, `build_all_name_lookups()`, the publish and
  manifest functions. A new reader, parser, downloader or check gets `@noRd`; a
  new backbone's `build_<name>()` gets `@rdname build_backend` + `@export` and a
  line in that page's *Sources*. Repository scripts reach internals with `:::`
  or `load_all()`.
- `output_dir = NULL` resolves through `.output_dir()` (option
  `taxifydb.output_dir`, else the session temp directory) and
  `manifest_path = NULL` through `.read_manifest()` (option `taxifydb.manifest`,
  else the published manifest). `build_all.R`, `build_enrichments.R` and
  `scripts/rebuild_register.R` set the options to this checkout.
- Hosts that serve browsers only (`hosts`, `clopla`, `chowdhury`) go through
  `.fetch_with_helper()`, which calls `getOption("taxifydb.fetch_helper")` and
  otherwise asks for the file by hand. `scripts/fetch-helper.R` sets the option
  and runs `scripts/py/cf_fetch.py`; its tests are in `scripts/tests/`.

## What This Is

R package `taxifydb`: the build pipeline for the `taxify` runtime. Downloads
raw source data, normalizes to the unified Darwin Core-like schema, and writes
the pre-compiled `.vtr` files that `taxify` consumes at runtime.

Two-repo split:

- `taxify` (runtime) — matching engine, S3 dispatch, enrichment join glue.
  Lean. No build deps. Does NOT need `taxifydb` to function with pre-built
  `.vtr` downloads.
- `taxifydb` (this repo) — every download/parse/normalize/index step. Has
  heavy build deps (curl, openxlsx2, RSQLite, rfishbase, ...). Only required
  when a user wants to build `.vtr` files themselves.

Acquisition and extraction workspaces sit in `datasets/`, which is gitignored
and carries an `.Rbuildignore` entry: they hold copyrighted sources that never
enter the repository or a tarball. `datasets/betsi` supplies the frozen
matrices that `data-raw/betsi_recovery.R` regenerates into `inst/extdata/betsi/`;
`datasets/collembola-monograph` is the same shape.

OFT, the freshwater trait and ecological-indicator enrichment being
reconstructed from primary publications, is its own private repository
(`gcol33/oft`). It is not held in this checkout's `datasets/`; it sits in a
separate `datasets/` workspace tree outside this checkout, and the single oft-side
script that reuses a helper from here finds this checkout through
`TAXIFYDB_ROOT`.
Its quarantined freshwaterecology.info export may never be redistributed or
read into a build, which is why `freshwaterecology` is catalogued in
`.enrichment_build_only` (`R/enrichment-registry.R`) with no manifest entry,
pinned by `tests/testthat/test-build-only-catalog.R`.

## Architecture

```
R/normalize.R              — normalize_backbone(), resolve_hierarchy()
R/precompute.R             — precompute_keys(), embed_accepted(),
                              precompute_backbone()
R/build_vtr.R              — build_vtr(), sha256()
R/build_enrichment_vtr.R   — build_enrichment_vtr()
R/diff.R                   — has_xdelta3(), create_delta(), apply_delta()
R/resolve_names.R          — resolve_enrichment_names() (cross-backbone)
R/build_name_lookup.R      — build_name_lookup(),
                              build_all_name_lookups()
R/check_versions.R         — upstream version check helpers
R/publish.R                — publish_release(), update_manifest(),
                              update_enrichment_manifest()
R/source-version.R         — backbone release identity: release_version_from_date(),
                              check_release_version(), checklistbank_release(),
                              source_last_modified() (#53, #54)

R/backend-<name>.R         — per-backend download / read / build_<name>()
R/build_backend.R          — build_backend(name, ...) dispatcher,
                              list_backends()
R/backend-wgsrpd.R         — reference geometry (not a backbone): WGSRPD Level 3
                              botanical regions -> wgsrpd.vtr (plant range polygons)
R/backend-meow.R           — reference geometry (not a backbone): MEOW marine
                              ecoregions -> meow.vtr (marine range polygons, #21)
R/register.R               — genus extractors, kingdom normalization,
                              resolve_genus_classification(), build_genus_register(),
                              build_backend_coverage(), build_register() (#23)
R/life-form.R              — family -> taxon_group / kingdom_group lookup table,
                              assign_life_form()

R/enrichment-helpers.R     — shared download helpers
R/enrichment-parsers*.R    — 24 parse_<name>() functions
R/enrichment-registry.R    — .enrichment_build_registry
R/build_enrichment.R       — build_enrichment(name, ...) dispatcher,
                              list_enrichments(),
                              enrichment_emergency_fallback()
R/trait-vocab.R            — controlled trait vocabularies (T-SITA, freshwater
                              fwt) and crosswalks: trait_vocab(scheme),
                              trait_crosswalk(scheme), .vocab_enrichment_meta() (#42)
R/betsi-recovery.R         — BETSI recovery: published BETSI-derived matrices ->
                              per-taxon enrichment assets. gen_spe(),
                              parse_betsi_recovery(), build_betsi_recovery(),
                              list_betsi_recovery(); frozen matrices in
                              inst/extdata/betsi/, data-raw/betsi_recovery.R (#42)
```

## Backends

19 backends. All built via the same `build_backend(name)` entrypoint.

| Backend | Format | Notes |
|---------|--------|-------|
| wfo | Zenodo ZIP / classification.csv | WFO Plant List, newest edition resolved through Zenodo concept record 7460141 (`wfo_latest_edition()`), so URL and version come from one record; maps `originalNameUsageID` (basionym link) to the unified `original_name_usage_id`, which taxify reads to place an unplaced (`UNCHECKED`) combination (gcol33/taxify#81) |
| col | DwC-A TSV | Catalogue of Life; maps `dwc:originalNameUsageID` to `original_name_usage_id` (gcol33/taxify#81) |
| colxr | flat DwC-A TSV (ChecklistBank) | COL Extended Release, the taxonomy GBIF.org serves by default; canonical `scientificName` with authorship in its own column, classification denormalized on every row, alphanumeric IDs; monthly, so the release is resolved from the ChecklistBank API not a fixed URL Carries a `gbif_key` column, the legacy GBIF taxon key(s) of the same name, crosswalked from the `gbif` backbone (#59; see the note below) |
| gbif | simple.txt.gz | GBIF backbone, denormalized hierarchy; `normalize_gbif` reinstates the infraspecific rank marker its `canonical_name` drops (see GBIF marker note below) |
| itis | SQLite | parent_tsn walk, needs RSQLite |
| ncbi | pipe-delimited .dmp | aggressive noise filter |
| ott | TSV (Open Tree) | NCBI+GBIF+WoRMS+IRMNG synthesis |
| worms | DwC-A (ChecklistBank) | marine taxa, denormalized; ChecklistBank double-quotes TSV fields, so the reader parses `"` as a quote, not `quote = ""` (see WoRMS quote note below). `read_worms` reads via `fread` + `unescape_quotes()`, NOT `read.delim` (#43); `build_worms` streams |
| euromed | CDM REST snapshot (NDJSON) | Euro+Med PlantBase, harvested live from the EDIT CyberTaxonomy CDM API (`api.cybertaxonomy.org/euromed`) by `scripts/py/crawlers/crawl_euromed.py` into a frozen `euromed.jsonl` + `nodes.tsv` snapshot (accepted taxa with nested synonyms; genus->family from node `treeIndex`). Replaces the frozen 2020 v1.2 flat file that could not refresh (#7). No working bulk export exists (the CDM `/dwca` and `/checklist/export` endpoints time out through the public proxy), so the per-taxon portal API is crawled |
| fungorum | (depends) | Index Fungorum |
| algaebase | ChecklistBank /nameusage/search | paginated API; /archive disabled (CC BY-NC) |
| fishbase | rfishbase `load_taxa()` + `synonyms()` | fishes; shared reader `.read_rfishbase_backbone()`; needs rfishbase |
| sealifebase | rfishbase (server = sealifebase) | non-fish aquatic; same shared reader |
| reptiledb | taxa.csv + synonyms.xlsx + checklist.xlsx | reptiles; CC-BY; synonyms from 2023-04 snapshot, order via family->order map; needs openxlsx2 |
| mdd | MDD.zip of CSVs | Mammal Diversity Database (ASM); accepted species file + `Species_Syn_Current` joined on a normalized binomial (species file uses `_`, synonym file uses a space); synonyms keyed on `MDD_normalized_original_combination` (the historical name), not the current-placement genus/epithet columns |
| avilist | extended `.xlsx` | AviList global bird checklist (merged the IOC / Clements / BirdLife split); no synonym table, so homotypic synonyms are recovered from `Protonym` (genus reassignment); needs openxlsx2 |
| lpsn | ColDP (`NameUsage.tsv`) via ChecklistBank | List of Prokaryotic names with Standing in Nomenclature (DSMZ); CC BY-SA; open ChecklistBank mirror (dataset 2015) since the DSMZ download is account-gated; `parentID` walk for classification; taxonomic (`col:status`) and nomenclatural (`col:nameStatus`) status axes kept apart |
| wcvp | pipe-delimited `wcvp_names.csv` (Kew) | vascular plants; CC BY; `taxon_name` is the rendered canonical (hybrids + infraspecific markers); acceptance derived from `accepted_plant_name_id` (self=accepted, other=synonym, empty=unplaced), not the nine `taxon_status` spellings. Kew does NOT field-wrap, and 0.06% of names carry genuine embedded `"` (e.g. `f. "A"`), so `read_wcvp` reads with `quote = ""` (opposite of WoRMS); optional data.table fread |
| lcvp | `tab_lcvp.rda` (idiv-biodiversity/LCVP) | vascular plants; MIT; loaded via base `load()` (no LCVP pkg dep); canonical assembled from `Input.Genus`/`Input.Epitheton`/`Rank`/`Input.Subspecies.Epitheton` (`nil` = species; `forma`->`f.`); synonym->accepted via `globalId.of.Output.Taxon`; `unresolved` kept as own accepted concept; no hybrids in input columns |

**COL XR `gbif_key` (#59).** GBIF serves occurrence records only for the numeric keys of its legacy backbone, and COL XR's alphanumeric IDs return 0 records; neither the DwC-A nor ChecklistBank's usage records carry a mapping between them. `build_colxr()` therefore adds a `gbif_key` column beside the untouched COL XR `taxon_id`, derived from the `gbif` backbone by `colxr_gbif_crosswalk()` (explicit `gbif_path`, else the published build in the manifest, since the keys must describe the backbone taxify serves, else a local `output/gbif/gbif.vtr` when the manifest lists none). Names are matched on canonical name, rank and authorship, with authorship compared without years, brackets, case or accents; a COL XR usage whose full authorship misses GBIF's tries its authors outside the brackets, then the name and rank alone where GBIF records no author. A GBIF usage naming a different author is never matched, and a GBIF synonym contributes its accepted taxon's key, since GBIF files a synonym's records under the accepted taxon. Several GBIF usages sharing a name give a `|`-delimited, ascending set of keys. Measured against `output/gbif` (2026-08-28) and `output/colxr` (2026-08-26): 89.2% of accepted species carry a key (exact authorship alone reached 15.0%); the rest are names newer than GBIF's backbone, and viruses, which GBIF does not hold. The md5 of the `gbif` build it read is recorded in the `.meta` as `gbif_key_source`.

**WoRMS quote note (#2, fixed in `worms-2026.07`).** ChecklistBank double-quotes its `Taxon.tsv` / `SpeciesProfile.tsv` string fields. `read_worms` (and the SpeciesProfile reader) must use `read.delim(quote = "\"")`, NOT `quote = ""` — with `quote = ""` the field-wrapping quotes are kept as literal characters, so 90.2% of `canonical_name` / `key_ci` / `key_normalized` / `authorship` came out wrapped in `"` (e.g. `"Aglaophamus malmgreni"`) and some quoted-field rows were mis-split (bibliographic text leaking into `taxon_id`). Runtime effect: exact match fails on the quotes, falls to fuzzy, and the quoted `accepted_name` then breaks every marine enrichment join. Using `quote = "\""` parses the double-quotes as quotes and strips them; only `"` is a quote (not `'`), so apostrophes in authorship (`d'Orbigny`, `O'Brien`) stay intact. After the fix: `canonical_name` quotes 1,406,915 -> 11 (the 11 genuine embedded quotes, e.g. `Gyrodactylus barbatuli f. "A"`), rows 1,559,455 -> 1,557,860. This was WoRMS-only: every other backbone and all enrichments have <=0.03% quoted, all genuine embedded quotes in informal/provisional names, so none needs the change. When rebuilding another delimited backbone/enrichment whose source wraps fields, prefer `quote = "\""` over `quote = ""`.

**WoRMS reader note (#43).** Parsing the quotes correctly is necessary but not sufficient: `read.delim` cannot read this file at all. `Taxon.tsv` holds 4,626 newlines and **59 lone carriage returns** inside quoted fields, and R reads a lone `CR` as a line terminator — in text mode it also loses bytes, so the file's 15,419,038 quote characters come back as 15,418,989. Parity breaks, `scan()` reaches a record it cannot close, and it returns **1,363,240 of 1,562,065 rows** (12.7% of the marine backbone missing, the last few hundred filled with fragments of the citation that broke it) reporting only a warning. `read_worms` therefore reads with `data.table::fread` (which reads bytes and returns every record) followed by `unescape_quotes()`, since `fread` leaves RFC 4180's `""` doubled where `read.delim` collapses it (Rdatatable/data.table#1109). `assert_worms_taxon_core()` then fails the build if any `taxonID` is missing or repeated, which is what a reader stopping partway through looks like from the inside. Published as `worms-2026.08`: **1,562,065 rows**, against 1,557,860 in `worms-2026.07`. `worms_species_profile.vtr` is republished under the same tag at the same 1,562,065 rows (one per taxon, up from 1,547,838) — it is read by the same reader. The same lone-CR hazard is why `delim_lf_reader()` splits blocks on `LF`/`CRLF` and never on a bare `CR`.

**GBIF infraspecific marker note (#45).** GBIF's `canonical_name` renders an infraspecific taxon without its rank connecting term (`Erica tenella tenella` for `Erica tenella var. tenella`, `Anacamptis morio litardierei` for `... nothosubsp. litardierei`), a rendering no other backbone and no botanical source produces, so anything keyed on the name misses — 108 of the 109 rank-marker residual pairs measured against a rebuilt wcvp were GBIF. It is not enrichment-specific: `accepted_name` carried the same dropped marker into every `add_data()`/`reconcile()` join. `gbif_render_infraspecific()` reads the marker back from the full `scientific_name` (which carries it) rather than mapping it from `rank`, because `rank` cannot tell a botanical subspecies from a zoological one and a zoological trinomial (`Panthera leo persica`) is correctly marker-less — so the marker is inserted only where the name's own rendering uses one. The marker is anchored on the epithet (the connecting term written immediately before the infraspecific epithet), which keeps a `f.` forma marker apart from an `L. f.` filius author. The reconstruction runs in `normalize_gbif` before `precompute_keys`, so `key_ci`/`key_normalized`, the embedded `accepted_name` and the genus register all pick up the corrected canonical. `.infraspecific_markers` (in `R/normalize.R`) is the shared marker vocabulary, used here and by Euro+Med's epithet/authorship parsing. **Requires a GBIF backbone rebuild + republish (build-heavy is dormant, so by hand) to reach published assets.**

## Enrichments

113 enrichments registered in `.enrichment_build_registry` (includes `fishbase`,
`sealifebase`, `groot`, `marine_distribution`, and the BETSI-recovery assets).
Ecoflora and FloraWeb are built into `.vtr` files
from frozen per-species scrape snapshots. Only 1 on-demand source remains
(Pignatti, copyrighted), catalogued in `.enrichment_scrape_only`
(`list_scrape_only_enrichments()`) and accessed by taxify's `add_pignatti()` via
the TR8 package. Licence-blocked candidate sources whose live terms permit
citation/scientific use only, not third-party redistribution, are recorded in
`.enrichment_build_only` (`list_build_only_enrichments()`) with each source's
licence provenance, so taxifydb builds no `.vtr`, writes no manifest entry, and
adds nothing to the cross-source trait registry for them: freshwaterecology.info
(#33; non-commercial, registration-gated, (c) BOKU -- read off the live
conditions.php) and NEMAPLEX (#31; UC Davis, licence-unstated: the live site
publishes no terms page, default copyright reserves it). A source leaves
that catalog for `.enrichment_build_registry` only if its live licence is
relicensed to permit redistribution. BETSI (#31, Collembola/soil inverts) was
catalogued here but reclassified OUT (#42): the decision is to serve it as
**informed-risk redistribution** -- licence unconfirmed, scientific reuse
intended, redistribution risk accepted -- not as a refuse-to-redistribute
source. It is not built yet only because there is no data on hand: the portal's
"Trait data request" page exports per-query CSV subsets but is currently
intermittently unreachable, and a known 2021 snapshot (`BETSI_220221.csv`, used
by the SLIME project) is not publicly committed. The serve decision, attribution
statement, provenance (Joimel et al. 2021 descriptor, Pey et al. 2014
thesaurus), and acquisition path (SLIME/Le Guillarme, Selenium harvest, or the
BETSI admins) are tracked in #42. Every built
enrichment goes through cross-backbone name resolution before its `.vtr` is
written:

1. `parse_<name>()` cleans the source to `canonical_name` + trait columns
2. `resolve_enrichment_names()` expands each name across every backbone
   (`list_backends()`)
3. `build_enrichment_vtr()` writes the indexed `.vtr` + `meta.json` sidecar

Group-based enrichments (GRIIS, WCVP, common_names, marine_distribution) pass
`group_cols` so deduplication respects the grouping column.

**A name's own concept keeps its rows (#58).** Expansion re-keys a source
concept under every accepted name some backbone gives it, so a species another
backbone sinks lands on the same (name, group) key as the name's own concept.
When the frame carries an authorship column (the one
`taxify::enrichment_authorship_col()` picks, which taxify's grouped homonym
guard reads), `.keep_own_concept()` in `R/resolve_names.R` drops the re-keyed
rows at every key the own concept reaches, before the reducer runs; a re-keyed
row still fills a key the own concept lacks, under its own authorship, and the
runtime guard decides it. Without the rule the trait-richest reducer kept
*Eucalyptus bicostata* Maiden, Blakely & Simmonds in Victoria under
*E. globulus* Labill. and *Quercus broteroana* O.Schwarz in Spain/Portugal under
*Q. robur* L., and taxify dropped both native ranges. Only `wcvp` is grouped and
authorship-bearing; `fishbase`/`sealifebase` (`author`, ungrouped) take the rule
on their next rebuild. Republished `wcvp` 2026-09-21: names with more than one
authorship 31,694 -> 27,305, row count unchanged at 4,908,476.

**Enrichment granularity: one source, many traits = columns; one trait, many
sources = separate enrichments.** Multiple traits from a single source are
columns in one enrichment (`pantheria`, `betsi_collembola_traits` with 9 trait
columns). The same trait recovered from several sources stays as separate
enrichments, never merged into a consensus column: body mass rides `pantheria`,
`elton_traits`, `animaltraits`, `amniote`, `phylacine`, `combine` and
`combine_imputed` as its own entry each ("shipped as its own enrichment, not as
a replacement for PanTHERIA or EltonTraits"), and the Collembola body-length
trio (`betsi_collembola_body_length`, `plazi_collembola_body_length`,
`monograph_collembola_body_length`) is the same pattern -- source-prefixed
columns (`betsi_body_length_mm` / `plazi_body_length_mm` /
`monograph_body_length_mm`) a consumer adds side by side, each carrying its own
licence, citation and `_n` / `_sources`. Merging multiple sources into ONE
enrichment is reserved for interchangeable labels with no per-source citation
obligation or cross-source comparison value: only `common_names` (GBIF + NCBI +
OTT) and `marine_distribution` (WoRMS + MEOW) do it. Keeping same-trait sources
apart is exactly what lets them be cross-validated against each other (Plazi vs
BETSI Pearson r = 0.906; Ellers vs the BETSI body-length floor r = 0.96).

**T-SITA trait vocabulary (#42).** The soil-fauna enrichments (Ellers,
ecomorphosis, the mined monographs, the BETSI body-length floor, and the
planned INRAE / monograph-payload multi-trait assets) each name their traits
their own way. `R/trait-vocab.R` gives them one shared controlled vocabulary:
T-SITA (Pey et al. 2014, CC BY -- the thesaurus BETSI itself is built on, 71
traits + 24 ecological preferences with stable ARK URIs). Two `inst/extdata`
assets back it: `tsita_vocab.csv` (the frozen thesaurus, one row per concept,
regenerated by `data-raw/tsita_vocab.R`) and `tsita_crosswalk.csv` (enrichment
column, and categorical value, -> T-SITA prefLabel; labels only, so a label can
never drift from its URI, which is resolved from the vocab). `tsita_vocab.csv`
is pulled from the **live** thesaurus: the T-SITA portal (`t-sita.cesab.org`) is
dead -- it 301-redirects to the same squatter that swallowed `betsi.cesab.org`
-- but the SKOS is served, keyless, by the Opentheso instance behind the
CEFE/CNRS ARK `ark:/66666/th558` (`opentheso.huma-num.fr`), and mirrored on
AgroPortal (slug `T-SITA`). `build_enrichment_vtr()` attaches a `tsita` block to
each built `meta.json` (per column: `trait_label` / `trait_uri`, plus a
`values` map for categorical traits) via `.vocab_enrichment_meta("tsita", name)`, keyed
on the enrichment name in the crosswalk -- O(1) per new enrichment, no
per-parser code. A trait axis with no faithful T-SITA concept (Ellers'
biogeographic temperature-zone class and thermal-niche breadth; pigmentation;
pseudocelli) is left out of the crosswalk rather than forced onto a near-miss:
the column keeps its own name and carries no T-SITA identifier. taxify reads
`meta$tsita` to expose canonical trait names; an enrichment with no crosswalk
row simply writes no `tsita` field.

**Freshwater trait vocabulary (`fwt`).** The freshwater enrichments
(`epa_freshwater`, `freshwater_insects_conus`, `disperse`, `thermofresh`,
`fishtraits`, `beukhof`, `fishbase`, `cefas_btrait`, `copepod_traits`) map
onto a second vocabulary through the same engine: `.vocab_schemes` in
`R/trait-vocab.R` registers each vocabulary (files, key and identifier
columns, meta field names), so a new vocabulary is one registry entry and
`build_enrichment_vtr()` writes one meta block per vocabulary with rows for
the enrichment (`meta$tsita`, `meta$fwt`). `fwt_vocab.csv` holds 25 trait
axes, each tagged `cross_group` (body size, thermal/current/pH/salinity/
trophic preference, thermal limits) or `within_group` with the organism
groups it applies to, and under each axis the classes of every definition
source (Tachet 2010, DS-187, FAA 2017, Barinova 2025, DISPERSE, Balon, ...)
with the source's own wording and, where stated, bounds on the axis's
canonical unit. Classes from different sources are compared by bounds or
linked by `exact_match` / `broader`, never merged. Both files are generated
by `scripts/vocab/build_fwt_vocab.py` in the OFT workspace, which reads the
Tachet/FAA/Barinova classes from its extraction keys; edit there, not here.

**BETSI recovery (#42).** BETSI's live portal is offline and no complete export
is recoverable, so `R/betsi-recovery.R` rebuilds the trait matrices individual
studies downloaded from BETSI and printed or deposited, into per-taxon assets.
Each source has a descriptor in `.betsi_recovery_sources`; `parse_betsi_recovery()`
dispatches on its `shape`. A `"fuzzy"` matrix (per-species % affinities across a
trait's modality bins) is validated (trait set, modalities, and the sum-to-100
invariant, all hard errors) and pivoted to one numeric column per
`<trait>__<modality>` bin (0-100) -- the full fuzzy vectors are kept, not
collapsed. A `"hard"` matrix (one scalar/categorical value per trait) is read and
type-checked into one column per trait. Provenance is per column, not per row: a
source can carry BETSI-derived columns beside its own primary ones, so each
column's tier (`betsi_export` / `betsi_derived` / `literature_reconstruction` /
`source_study`) is written to `meta.json`'s `provenance` block by
`.betsi_recovery_provenance()` (via `build_enrichment_vtr(provenance = )`), never
flattened onto rows it does not describe. The frozen matrices live in
`inst/extdata/betsi/` (committed; regenerated from the local
`datasets/betsi/compiled/raw/` sources by `data-raw/betsi_recovery.R`), and each
recovery asset is a normal `.enrichment_build_registry` entry (with a
`provenance_fn`) built through the shared pipeline. `build_betsi_recovery()` /
`list_betsi_recovery()` scope the recovery subset; `gen_spe()` builds the
6-letter `GEN_SPE` code the code-keyed matrices key on; `resolve_betsi_codes()`
decodes the legend-less INRAE codes against a Collembola reference pool, with
`inrae_genus_dict()` supplying the bespoke genus abbreviations and the unresolved
dropped, never guessed. Assets: `betsi_earthworm_traits`
(Pelosi 2014, 11 earthworm species x 7 fuzzy traits, gap G2), `betsi_collembola_traits`
(Lu 2025, 26 Collembola species, hard-value; 6 BETSI-derived traits + 3 the study
measured itself, gap G1 -- pigment/ocelli/furca), and `inrae_collembola_traits`
(the two Data INRAE deposits UU2FQT/UCYSLH decoded and merged, 135 Collembola
species x 7 shared fuzzy traits -- ocelli, furca, post-antennal organ,
pigmentation, body shape, scales, reproduction, gap G1). The INRAE source is
`sparse`: it records different traits for different species (post-antennal organ
for a minority), so the fuzzy parser keeps a wholly-absent trait block as NA but
rejects a partial one, rather than dropping the species to force a complete
rectangle. Body length (incompatible bin schemes across the two deposits, covered
by four dedicated length assets), trichobothria (one deposit only) and
ecomorphosis (its own asset) are not carried.

`marine_distribution` is the marine analogue of the WCVP range table (#21): a
`canonical_name` + `region_code` + `native_status` asset so taxify's
`region=`/`coords=` filter can constrain animal/marine matches, not just plants.
WoRMS distributions are not in the ChecklistBank export, so they are harvested
per taxon from the WoRMS REST API (`scripts/py/crawlers/crawl_worms_distributions.py`,
a multi-day throttled crawl like euromed) keyed on Marine Regions localities
(MRGID). `scripts/py/crawlers/crosswalk_mrgid_meow.py` rolls each MRGID up to the
MEOW ecoregion(s) it falls in (point-in-polygon against the frozen MEOW
GeoJSON), and `parse_marine_distribution()` joins the two frozen snapshots. Its
`region_code` is the MEOW ECO_CODE, the same key `backend-meow.R`'s `meow.vtr`
geometry is indexed on, so the runtime coords->region path is a drop-in beside
`wgsrpd.vtr`. Both the WoRMS snapshot and the MEOW GeoJSON are frozen as
`marine-snapshots-*` release assets (the WoRMS full copy is request-gated and
the MEOW download is a form-gated shapefile with no stable URL).

`gidias` carries two grains in one `.vtr`, keyed on `affected_taxon`: `"Any"`
(every record for the species) plus one row per affected native taxon (`Plant`,
`Invertebrate`, `Vertebrate`, `Microbe`, `Fungi`). The `"Any"` row is not the
union of the others and cannot be dropped — it is the only one carrying SEICAT
and the negative records with no affected taxon recorded, so a door reading
gidias without a group must select `affected_taxon == "Any"`.

**Location-keyed sources need a mapping guard (`alien_first_records`, v4.0).**
Seebens et al. moved from one `freedata` xlsx to a relational Darwin Core-style
release (dataset + location + taxonomy + sources tables), renaming every column
and 24 of its locations — "United States" to "United States of America" alone
is 8,050 records. `parse_alien_first_records()` maps location names to ISO
alpha-2 through `.seebens_region_map`, and a map keyed on wording turns any
rename into silently dropped rows, so an unmapped non-empty location is now a
hard error naming the offenders. The lookup folds accents, case and punctuation
first (`fold_accents()`, widened to the whole Latin-1 letter block), which
absorbs the respellings that are only cosmetic ("Reunion", "Curacao",
"Timor-Leste") and leaves the map holding genuinely distinct wordings; a build
asserts no two wordings fold together onto different countries. Locations with
no country (`"Aegean Sea"`, `"USACanada"`) stay `NA` in the map so they read as
known rather than missing. The two lookup tables are keyed on (id, verbatim
spelling), not on the id — 557 rows for 268 locations, 56,971 for 28,822 taxa —
so joining them without deduplicating the id first fans the record table out
instead of failing.

**A first-record location is the release's own region, not its country
(`alien_first_records`, gcol33/taxify#81).** The release's locations are
non-overlapping: Seebens et al. (2017, Methods) standardized them into "282
non-overlapping regions (countries and sub-national regions such as islands)",
so the United States of America location excludes Hawaii and Alaska. The group
column is `location`: the ISO alpha-2 code for a location that is a whole
country, the location's own name for one listed in `.seebens_subnational`
(`Hawaii`, `Canary Islands`, `Crozet Islands`). `country_code` is kept on every
row for an explicit roll-up. Folding the parts into their country dated 665
v4.0 country records from an island's earlier year and created 3,541 country
records from island-only ones. A new location that is part of a country needs
an entry in both maps.

**A first record is a minimum over records (`alien_first_records`, #46).** The
served year for a species x country is the earliest present-preferred year, and
that reduction (`.keep_earliest_first_record()`) runs twice: once in the parser
per verbatim name x country, and again after cross-backbone name resolution at
the accepted-species grain, wired through `resolve_enrichment_names(reduce_fn=)`
from the registry entry. Without the second pass the generic
`.dedup_keep_richest` collapse kept whichever synonym row had the most populated
columns, so a concept could be served a later year than the source states or a
synonym's convention marker. The two markers the release uses instead of a date
— 1492 (the Columbian-era zero) and 1500 (a "before ~1500" rounding; 473 and
5,076 records in v4.0 against single digits for every neighbouring year,
`.alien_first_record_sentinels`) — are dropped to `NA` at parse time so neither
can win the reduction or be served as a year; the verbatim column keeps the raw
value.

**Not every delimited file has one encoding.** The v4.0 dataset table is
semicolon-delimited and UTF-8 except for 679 lines that are latin1, so no single
`fileEncoding` reads it: UTF-8 errors on those lines, latin1 mojibakes the 2,739
genuine UTF-8 sequences everywhere else. `.read_delim_utf8()` reads the bytes,
splits lines, and normalizes each through `.to_utf8()` before parsing, deciding
the encoding per line. Reach for it rather than `fileEncoding` whenever a source
turns out to be mixed. One name (`Aster subulatus var parviflorus (Nees) Sünd`)
is double-encoded in the deposit itself and is left as it arrives.

Darwin Core writes identifiers in camel case, so `taxonID` sanitizes to
`taxonid` with no separator for `.is_bookkeeping_col()`'s `.*_id` rule to catch;
the DwC spellings are named there explicitly, listed rather than caught by a
general `.*id` because trait values end the same way (`hybrid`, `diploid`).

## Genus Register

`genus_register.vtr` (one row per genus: classification + `kingdom_group` /
`taxon_group` / `life_form`) and `backend_coverage.vtr` (long format, one row
per genus x backend) are the cross-backbone index `taxify()`'s
`kingdom_group`/`taxon_group`/`life_form` output and `inspect()` read (#23).
Both are built here, not on the taxify runtime side, so every user downloads
the same published register regardless of which backbones they have
installed locally — taxify's own `build_genus_register()` used to assemble it
from whatever the caller happened to have on disk, so two users running
identical code could get different `kingdom_group`/`taxon_group` output.

`build_register()` (or `build_genus_register()` / `build_backend_coverage()`
individually) unions the fixed 13-backbone set `register_backbones()` returns
(every backbone except Fungorum and AlgaeBase) via the extractor registry in
`R/register.R`. Each backbone's `.vtr` resolves, in order: an explicit
`backbone_paths` override, a local `<name>/<name>.vtr` build in the output
directory, or the version published in the manifest (downloaded into
`<output_dir>/_cache/`). `resolve_genus_classification()` picks one winning
row per genus: accepted before provisional before synonym, then the kingdom
with the most accepted species in any one source, then the (kingdom, family)
occupant with the most, then `.register_priority()`. Family comes from that
row, higher ranks only from rows agreeing with its kingdom and family; genera
accepted in more than one kingdom get `multi_kingdom = TRUE`.
`kingdom_group`/`taxon_group`/`life_form` come from `R/life-form.R`'s family
lookup table. Coverage stamps each backbone with the manifest's `latest` when
the file is the published build (content id), else `NA` with a warning.
Each `.vtr` publishes under its own
release tag like a backbone (`genus_register-<version>`,
`backend_coverage-<version>`), and both are recorded in `manifest.json`'s
`backends` block (alongside `wgsrpd`/`meow`, the other non-taxonomic
reference assets built there).

## Building locally

```bash
# Install the package
Rscript -e "devtools::install_local('.', upgrade = 'never')"

# Build one backend
Rscript build_all.R itis output/itis

# Build all backends
Rscript build_all.R all output

# Build one enrichment
Rscript build_enrichments.R woodiness

# Build all enrichments
Rscript build_enrichments.R all

# Publish (after build; the version is read from output/itis/itis.meta)
Rscript build_all.R publish itis
```

Direct package API (equivalent):

```r
library(taxifydb)
build_backend("itis", output_dir = "output/itis")
build_enrichment("woodiness", output_dir = "output/enrichment/woodiness")
update_manifest("manifest/manifest.json", "itis", "2026.05",
                "output/itis/itis.vtr")
```

**Sidecars and the `extras` block.** A backbone may publish a sidecar `.vtr`
next to it — COL and WoRMS both write a species profile (habitat flags). The
manifest records it under `extras: [{name, url, size, sha256}]`, and that entry
is the runtime's only record of where the file lives: `taxify`'s `download.R`
reads it to fetch the sidecar into the same versioned directory as the
backbone. So `update_manifest(extras = )` distinguishes three cases —
`NULL` (the default) leaves whatever the manifest already records, a path
vector replaces it, and `character(0)` removes the block. This is deliberately
unlike the delta fields on the line above (`delta_from`, `delta_url`,
`delta_size`, and `delta_from_content_id`: the md5 of the base build, which
`create_delta()` writes to `<backend>.xdelta.base` and taxify requires before it
applies a patch), which ARE cleared when a release carries no patch: a delta URL
names the release being written and would 404,
where a sidecar keeps the tag it was published under and stays reachable
across releases that do not ship one. A build that wrote no sidecar passes
nothing and so preserves; one that did passes every
`output/<backend>/<backend>_*.vtr` it wrote. The artifact set of a build
directory is derived in one place, `.backbone_artifacts()` (`R/publish.R`), and
read from there by both the release upload (`scripts/publish_backbone_release.R`)
and the manifest update (`scripts/update_manifest_entry.R`, used by both builds
and the taxify runtime sync), so a release and its manifest entry name the same
files.

**Content-addressed copies keep re-cut bytes recoverable (#47).** A release
asset is a moving pointer: `<name>.vtr` is uploaded with `--clobber`, and a
re-cut under the same tag (a rolling `enrichment-<version>`, or a backbone tag
republished like `gbif-2026.08`) overwrites it in place with no GitHub history,
so a lock or README that recorded the old `content_id` could no longer resolve
it to bytes. So beside the rolling copy, `publish_release()` and
`publish_enrichment_release()` also upload each build's bytes once under
`<name>-<content_id>.vtr` (`.upload_content_addressed()`) — a name that is the
bytes, never clobbered, skipped when already on the release. The manifest
records its URL as `content_url` beside `content_id`; a re-cut adds a new
content-addressed asset rather than destroying the prior one, so every
`content_id` published since stays fetchable. Every release path goes through
those two functions, so none can publish without the copy: `build-light.yml`
and `build-heavy.yml` call `scripts/publish_backbone_release.R`,
`publish-enrichment.yml` calls `publish_enrichment_release()`. A release is
created when missing and never deleted, since deleting a re-cut tag would take
the earlier cut's content-addressed copy with it. `check_manifest_coverage.R`
requests every `content_url` either manifest records with HEAD and reports
`content_missing` for one that does not resolve. The retrieval and local-store
halves (`taxify_download_enrichment(content_id=)`, a version-keyed enrichment
cache) live in the `taxify` runtime repo and are tracked there.

## CI

Five workflows under `.github/workflows/`:

- `build-light.yml` — Ubuntu hosted runner, 16 backbones (ITIS, NCBI, OTT,
  WoRMS, FishBase, SeaLifeBase, Reptile Database, WFO, WCVP, LCVP, Fungorum,
  AlgaeBase, Euro+Med, MDD, AviList, LPSN) plus the two reference-geometry
  artifacts (WGSRPD, MEOW), twice a year + manual dispatch
- `build-heavy.yml` — COL, COL XR and GBIF. **Dormant**: it targets
  `self-hosted` and no runner is registered, so its crons are commented out
  and the three are built locally and published by hand
- `check-enrichment-versions.yml` — weekly cron, opens/updates a GitHub
  issue labeled `enrichment-outdated` when upstream versions advance
- `check-manifest-coverage.yml` — weekly cron, opens/updates an issue labeled
  `manifest-drift` when a release, an asset's bytes, the runtime manifest or
  the published register falls out of step
- `publish-enrichment.yml` — cuts the rolling `enrichment-<version>` release

**The genus register and backend coverage have no workflow.** They union every
backbone's `.vtr` (~8 GB of input), so they are built locally and published by
hand, and they therefore go stale silently whenever the backbone set changes:
the tag, the bytes and both manifests all stay correct while the register
carries none of the new backbone's genera. That happened to COL XR, which was
added to `.register_extractors` two days after the 2026.08 pair was cut.
`check_manifest_coverage.R` now compares the backbone list each register records
in its `.meta` against `.register_extractors`, so the gap surfaces weekly
instead of on the next rebuild.

**A backbone release is named for the source release, never the build month
(#53, #54).** The version is the tag, the manifest's `latest` and what
`taxify_lock()` stamps downstream, so a build month in its place records a
taxonomy date that is not the taxonomy's: `col-2026.08` was the COL 2025 Annual
Checklist, `wfo-2026.08`/`wfo-2026.09` were WFO Plant List 2024-12, GBIF wrote
`version=current`. Each builder resolves its version from the place it downloads
from, through `R/source-version.R`: a pinned release constant that also builds
the URL (COL, GBIF, LCVP tag, AviList, Reptile DB checklist, the Euro+Med and
MEOW snapshots, the WGSRPD commit), the record the download is chosen from (WFO
Zenodo concept record, COL XR), `checklistbank_release()`'s `issued` date for a
ChecklistBank `/archive` (WoRMS, LPSN, Fungorum, AlgaeBase), the download's
`Last-Modified` for a file republished in place (WCVP, ITIS, NCBI), the newest
rfishbase snapshot passed to every table read (FishBase, SeaLifeBase), or the
version the archive names (MDD). `write_backbone_meta()` refuses a version that
cannot name a release (`check_release_version()`), and every publish path reads
it back from the `.meta` through `.backbone_release_version()`
(`scripts/backbone_version.R` for the workflows); `publish_release()` and
`update_manifest()` stop when handed a different one. Measured when this landed:
Fungorum's ChecklistBank dataset was issued 2024-04 and AlgaeBase's 2021, both
served under `2025.04`/`2026.0x`.

Two cuts of the same source release share a tag and are told apart by
`content_id`. Tags cut under the old scheme share the `YYYY.MM` namespace
(`wfo-2026.06` was a June build of WFO 2024-12, and is also the name of the WFO
June 2026 edition), and releases from before #47 carry no content-addressed
copy, so `publish_release()` fetches a rolling `.vtr` that has none and uploads
it under `<name>-<content_id>.vtr` before clobbering it. For the same reason
`check_manifest_coverage.R` takes a backbone's latest release as the tag whose
`<backend>.vtr` was uploaded most recently, and the delta action patches from the
version the manifest records rather than from the newest other tag.

Both builds gate their delta, release, manifest commit and runtime sync behind
`vtr_changed()` (`scripts/vtr_changed.R`). A build is a change when its `.vtr`
differs from the `full_sha256` the manifest records, or when the manifest's
`latest` differs from the source release the build recorded. The first keeps a
backbone reading a pinned source from re-releasing identical bytes that every
taxify user would refetch; the second re-releases a frozen source once under the
tag that says what it is. The gate fails open: no manifest, no entry, no
recorded hash and a first-ever build all count as changed.

Membership is by measured size, not by guess. OTT (3.7M rows) and NCBI (2.8M)
build on the hosted runner today, so anything under them belongs there: that
is what moved WFO, WCVP, LCVP, Fungorum, AlgaeBase and Euro+Med (147k rows)
out of build-heavy, where they had sat since before anything was measured.
Only GBIF (6.4M) and COL (5.3M) are above the whole hosted set. Streaming
raised that ceiling once already -- WoRMS went to 7m31s on Ubuntu after #43 --
so re-measure before assuming COL still needs the big box.

All workflows install `taxifydb` from the repo's source (`devtools::install_local(".")`)
and call the package API directly.

## Dependencies

- R >= 4.1
- Imports: vectra, curl, digest, jsonlite, utils
- Suggests: DBI, RSQLite (ITIS only); openxlsx2 (xlsx enrichments);
  rfishbase (fishbase only); taxify (cross-backbone name resolution)
- System: xdelta3 (for binary diffs); gh CLI (publishing)
