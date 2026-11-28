# EuroSL (European standard list for biological observation data): SQLite -> .vtr
#
# EuroSL is the taxonomic reference list of the ESy vegetation expert systems
# (RESY) and of EIVE, maintained by Florian Jansen (Landscape Ecology,
# University of Rostock). Vascular plants and bryophytes come from Euro+Med
# PlantBase (bryophytes after Hodgetts et al. 2020), lichens from the Lichen
# Checklist of the Alps (Nimis et al. 2018), charophytes from Schubert et al.
# 2024 and marine algae from AlgaeBase/WoRMS, plus EuroSL's own EIVE
# amendments (aggregates, hybrids, autonyms and further synonyms).
#
# The release is one gzipped SQLite file with two tables:
#
#   Version   one row, the release date in a column named `Sys.Date..`
#   EuroSL    every usage, accepted and synonym, one row each
#
# Facts about the source the reader relies on, each checked against the
# 2026-11-24 release (158,173 rows) and the column definitions at
# https://eurosl.infinitenature.org/metadata/:
#
#   1. `status` is "Accepted" or "Synonym" and nothing else. A synonym's
#      `TaxonConceptID` is the accepted row's `TaxonUsageID`; every one of the
#      94,765 synonyms points at an accepted row, never at another synonym.
#   2. `TaxonUsageID` is a row number re-encoded each release; `UUID` is the
#      source's own identifier (the Euro+Med UUID) and links a taxon across
#      releases, so it is the `taxon_id` written here and `TaxonUsageID` is kept
#      as `eurosl_usage_id`.
#   3. `TaxonName` is unique over the whole table. Names occurring more than
#      once in Euro+Med are flagged `ambiguous` and their synonyms were removed
#      by EuroSL, so no homonym needs resolving here.
#   4. `parentTaxonID` is filled for accepted rows only. The roots are
#      "Plantae" (no parent) and "Lichens" (its own parent), so the hierarchy
#      walk must stop on a self-loop.
#   5. A misapplied usage is not a status. It is written into the name or the
#      author citation as `sensu X` or `auct.`, e.g. "Verrucaria laevata sensu"
#      + "Koerb. non Ach. nec auct." -- Koerber's misapplication of Acharius's
#      name. The same words preceded by `non` / `nec` say the opposite, that
#      the usage *excludes* a misapplication ("(Anzi) Arnold non sensu Arnold"),
#      and those are plain synonyms. 343 synonyms are misapplications, almost
#      all from the lichen checklist, and 178 of their bare names are also a
#      taxon of their own in EuroSL. A misapplied synonym names a different
#      organism than the name's type, so it is dropped: its string must not
#      resolve to the concept it was misapplied to. Nine accepted lichen
#      concepts are themselves a taxon in a misapplied sense ("Caloplaca
#      marmorata auct. non"); they stay accepted under the name EuroSL writes,
#      which the bare binomial does not match.
#   6. `doubt` (Euro+Med only) marks a taxon or name in doubt. On an accepted
#      row it is written as status DOUBTFUL, which keeps the row its own
#      concept while ranking it below a firmly accepted one; the flag itself is
#      kept as `doubtful` on every row.
#
# The kingdom follows the group: vascular plants, bryophytes and charophytes
# are Plantae, lichens are Fungi, and EuroSL's marine algae are placed by
# phylum (Ochrophyta -> Chromista, Cyanobacteria -> Bacteria, the green and red
# algae -> Plantae).
#
# Licence: the downloads page states none. Integration into taxify was cleared
# on 2026-11-28 (gcol33/taxify#99). The vascular plant and bryophyte layers are
# Euro+Med PlantBase content and are cited with it.

.eurosl_url <- "https://eurosl.infinitenature.org/EuroSL/latest/EuroSL.sqlite.gz"

.eurosl_group_kingdom <- c(V = "Plantae", B = "Plantae", C = "Plantae",
                           L = "Fungi", A = "Plantae")
.eurosl_phylum_kingdom <- c(Ochrophyta = "Chromista", Cyanobacteria = "Bacteria")

# EuroSL rank labels that are not already a rank taxify reads after upper-
# casing. An aggregate is written the way COL writes it, so
# taxify::normalize_aggregate_name() gives the row its canonical "aggr." form.
.eurosl_rank_map <- c(
  "Aggregate"                = "SPECIES AGGREGATE",
  "Coll. species"            = "COLL. SPECIES",
  "Unranked (infraspecific)" = "UNRANKED",
  "Unranked (infrageneric)"  = "UNRANKED",
  "taxon root"               = "UNRANKED",
  "Suprageneric Taxon"       = "UNRANKED"
)


#' Download and unpack the EuroSL SQLite release
#'
#' @param dest Character. Destination directory.
#' @param verbose Logical.
#' @return Path to the unpacked `EuroSL.sqlite`.
#' @export
download_eurosl <- function(dest = tempdir(), verbose = TRUE) {
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  gz <- file.path(dest, "EuroSL.sqlite.gz")
  if (verbose) {
    message("Downloading EuroSL (~12 MB)...")
    message(sprintf("  URL: %s", .eurosl_url))
  }
  h <- curl::new_handle(connecttimeout = 60, timeout = 600)
  curl::curl_download(.eurosl_url, gz, handle = h, quiet = !verbose)

  out <- file.path(dest, "EuroSL.sqlite")
  src <- gzfile(gz, "rb")
  on.exit(close(src), add = TRUE)
  dst <- file(out, "wb")
  on.exit(close(dst), add = TRUE)
  repeat {
    chunk <- readBin(src, "raw", 1e7)
    if (!length(chunk)) break
    writeBin(chunk, dst)
  }
  out
}


#' Read the EuroSL tables from the unpacked SQLite file
#'
#' @param path Character. Path to `EuroSL.sqlite`.
#' @return A list with `taxa` (the `EuroSL` table) and `release` (the date in
#'   the `Version` table, `YYYY-MM-DD`).
#' @noRd
eurosl_tables <- function(path) {
  for (pkg in c("DBI", "RSQLite")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(sprintf("%s is required to read the EuroSL SQLite release.", pkg),
           call. = FALSE)
    }
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  ver <- DBI::dbGetQuery(con, "SELECT * FROM Version")
  if (nrow(ver) != 1L || ncol(ver) < 1L) {
    stop("EuroSL: the Version table does not hold exactly one release date.",
         call. = FALSE)
  }
  list(taxa = DBI::dbGetQuery(con, "SELECT * FROM EuroSL"),
       release = source_date_from(ver[[1L]][[1L]]))
}


#' Which EuroSL usages are misapplications
#'
#' A usage is misapplied when its name and author citation together carry a
#' `sensu` or `auct.` token that is not negated by the token before it
#' (`non` / `nec`): "Verrucaria laevata sensu Koerb. non Ach." is Koerber's
#' misapplication, "Lecidea sapinea (Fr.) Zahlbr. non sensu Vain." is the name
#' in its own sense.
#'
#' @param name,author Character vectors of `TaxonName` and `NameAuthor`.
#' @return Logical vector.
#' @noRd
eurosl_misapplied <- function(name, author) {
  full <- trimws(paste(ifelse(is.na(name), "", name),
                       ifelse(is.na(author), "", author)))
  vapply(strsplit(full, "[[:space:]]+"), function(tok) {
    hit <- which(tok %in% c("sensu", "auct.", "auct"))
    if (!length(hit)) return(FALSE)
    prev <- ifelse(hit > 1L, tok[pmax(hit - 1L, 1L)], "")
    any(!prev %in% c("non", "nec"))
  }, logical(1L))
}


#' Read and normalize the EuroSL SQLite release
#'
#' @param path Character. Path to the unpacked `EuroSL.sqlite`.
#' @param verbose Logical.
#' @return A normalized data.frame ready for [precompute_backbone()], with the
#'   release date in attribute `"release"`.
#' @export
read_eurosl <- function(path, verbose = TRUE) {
  tabs <- eurosl_tables(path)
  d <- tabs$taxa
  chr <- function(x) {
    x <- trimws(as.character(x))
    x[!is.na(x) & !nzchar(x)] <- NA_character_
    x
  }
  for (col in c("group", "TaxonUsageID", "TaxonName", "NameAuthor", "status",
                "TaxonConceptID", "TaxonRank", "parentTaxonID", "UUID",
                "AccordingTo", "secName")) {
    d[[col]] <- chr(d[[col]])
  }
  if (verbose) {
    message(sprintf("  %s usages, release %s",
                    format(nrow(d), big.mark = ","), tabs$release))
  }

  bad <- setdiff(unique(d$status), c("Accepted", "Synonym"))
  if (length(bad)) {
    stop(sprintf("EuroSL: unknown status value(s): %s",
                 paste(bad, collapse = ", ")), call. = FALSE)
  }

  mis <- eurosl_misapplied(d$TaxonName, d$NameAuthor) & d$status == "Synonym"
  if (verbose && any(mis)) {
    message(sprintf("  %s misapplied synonym(s) dropped",
                    format(sum(mis), big.mark = ",")))
  }
  d <- d[!mis, , drop = FALSE]

  accepted <- d$status == "Accepted"
  usage_to_uuid <- stats::setNames(d$UUID, d$TaxonUsageID)

  # Higher classification of every accepted row from the parent links. A row
  # at a target rank is its own ancestor at that rank.
  tree <- data.frame(
    id        = d$TaxonUsageID[accepted],
    parent_id = d$parentTaxonID[accepted],
    rank      = d$TaxonRank[accepted],
    name      = d$TaxonName[accepted],
    stringsAsFactors = FALSE
  )
  tree$parent_id[!is.na(tree$parent_id) & tree$parent_id == tree$id] <- NA
  ranks <- c("phylum", "class", "order", "family", "genus")
  tree <- resolve_hierarchy(tree, target_ranks = ranks, max_depth = 40L)

  # A synonym carries its accepted concept's classification, except its own
  # genus: its own name at genus rank, the first word of its name below genus
  # (a section or a species is written in its genus), none above it.
  concept <- match(d$TaxonConceptID, tree$id)
  cls <- lapply(stats::setNames(ranks, ranks), function(r) {
    tree[[paste0("resolved_", r)]][concept]
  })
  rank_l <- tolower(d$TaxonRank)
  above_genus <- rank_l %in% c("subtribe", "tribe", "subfamily", "family",
                               "order", "superorder", "subclass", "class",
                               "subdivision", "division", "phylum",
                               "suprageneric taxon", "taxon root")
  infrageneric <- rank_l %in% c("subgenus", "section", "subsection", "series",
                                "unranked (infrageneric)")
  below_genus <- !above_genus & !infrageneric & rank_l != "genus"
  first_word <- sub("[[:space:]].*$", "", d$TaxonName)
  syn <- !accepted
  cls$genus[syn & rank_l == "genus"] <- d$TaxonName[syn & rank_l == "genus"]
  cls$genus[syn & (below_genus | infrageneric)] <-
    first_word[syn & (below_genus | infrageneric)]
  cls$genus[syn & above_genus] <- NA_character_

  kingdom <- unname(.eurosl_group_kingdom[d$group])
  by_phylum <- unname(.eurosl_phylum_kingdom[cls$phylum])
  kingdom[!is.na(by_phylum)] <- by_phylum[!is.na(by_phylum)]

  rank <- ifelse(d$TaxonRank %in% names(.eurosl_rank_map),
                 unname(.eurosl_rank_map[d$TaxonRank]), d$TaxonRank)
  doubtful <- !is.na(d$doubt) & as.integer(d$doubt) == 1L
  status <- ifelse(accepted, ifelse(doubtful, "DOUBTFUL", "ACCEPTED"),
                   "SYNONYM")

  # Epithets are read from the name without its aggregate marker, so
  # "Achillea millefolium agg." splits as a species, and only below genus.
  bare <- sub(" aggr\\.$", "",
              taxify::normalize_aggregate_name(d$TaxonName, toupper(rank)))
  split <- split_scientific_name(bare, cls$genus)
  split$specific[!below_genus] <- NA_character_
  split$infraspecific[!below_genus] <- NA_character_
  out <- data.frame(
    taxon_id               = d$UUID,
    canonical_name         = d$TaxonName,
    taxon_rank             = rank,
    taxonomic_status       = status,
    accepted_name_usage_id = ifelse(accepted, NA_character_,
                                    unname(usage_to_uuid[d$TaxonConceptID])),
    parent_name_usage_id   = unname(usage_to_uuid[d$parentTaxonID]),
    family                 = cls$family,
    genus                  = cls$genus,
    specific_epithet       = split$specific,
    infraspecific_epithet  = split$infraspecific,
    authorship             = d$NameAuthor,
    kingdom                = kingdom,
    phylum                 = cls$phylum,
    class                  = cls$class,
    order                  = cls$order,
    eurosl_group           = d$group,
    eurosl_usage_id        = d$TaxonUsageID,
    doubtful               = doubtful,
    according_to           = d$AccordingTo,
    name_according_to      = d$secName,
    stringsAsFactors       = FALSE
  )
  out$parent_name_usage_id[!is.na(out$parent_name_usage_id) &
                             out$parent_name_usage_id == out$taxon_id] <- NA

  if (verbose) message("Normalizing to unified schema...")
  col_map <- list(
    taxon_id               = "taxon_id",
    canonical_name         = "canonical_name",
    taxon_rank             = "taxon_rank",
    taxonomic_status       = "taxonomic_status",
    accepted_name_usage_id = "accepted_name_usage_id",
    family                 = "family",
    genus                  = "genus",
    specific_epithet       = "specific_epithet",
    authorship             = "authorship",
    infraspecific_epithet  = "infraspecific_epithet"
  )
  extra_cols <- list(
    kingdom = "kingdom", phylum = "phylum", class = "class", order = "order",
    parent_name_usage_id = "parent_name_usage_id",
    eurosl_group = "eurosl_group", eurosl_usage_id = "eurosl_usage_id",
    doubtful = "doubtful", according_to = "according_to",
    name_according_to = "name_according_to"
  )
  res <- normalize_backbone(out, col_map, extra_cols)
  attr(res, "release") <- tabs$release
  res
}


#' Build the EuroSL backbone .vtr from source
#'
#' @param output_dir Character. Output directory.
#' @param version Character or NULL. Defaults to the release date in the
#'   SQLite file's `Version` table, as `YYYY.MM` (`2026.11`).
#' @param verbose Logical.
#' @return Path to the .vtr file (invisibly).
#' @export
build_eurosl <- function(output_dir = "output/eurosl", version = NULL,
                         verbose = TRUE) {
  tmp <- tempfile("eurosl_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  db <- download_eurosl(dest = tmp, verbose = verbose)
  df <- read_eurosl(db, verbose = verbose)
  source_date <- attr(df, "release")
  # EuroSL dates its release to the day and releases about once a year, so the
  # release is named for its month, as the other dated sources are; the day
  # stays in source_date.
  if (is.null(version)) {
    version <- gsub("-", ".", substr(source_date, 1L, 7L), fixed = TRUE)
  }

  if (verbose) message("Precomputing keys and embedding synonyms...")
  df <- precompute_backbone(df)

  vtr_path <- file.path(output_dir, "eurosl.vtr")
  build_vtr(df, vtr_path, "eurosl", version, .eurosl_url, source_date)

  invisible(vtr_path)
}
