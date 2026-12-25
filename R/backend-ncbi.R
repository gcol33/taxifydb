# NCBI Taxonomy: taxdump -> normalized data.frame -> .vtr
#
# NCBI taxonomy uses pipe-delimited .dmp files:
#   - names.dmp: tax_id | name | unique_name | name_class
#   - nodes.dmp: tax_id | parent_id | rank | ...
#   - merged.dmp: old_id | new_id (merged taxa)
#
# The taxonomy is molecular-centric and noisy. Environmental samples and
# unclassified entries are left out, and so is every node of a rank outside
# .ncbi_keep_ranks. The lineage is read before that filter: many nodes hang
# below a clade, a species group or an "unclassified" node.

.ncbi_url <- "https://ftp.ncbi.nlm.nih.gov/pub/taxonomy/new_taxdump/new_taxdump.tar.gz"

.ncbi_keep_ranks <- c(
  "species", "genus", "family", "order", "class", "phylum", "kingdom",
  "superkingdom", "domain", "subspecies", "varietas", "forma", "subgenus",
  "subfamily", "superfamily", "suborder", "infraorder", "subclass",
  "subphylum", "tribe", "subtribe"
)

.ncbi_skip_patterns <- c(
  "^environmental samples",
  "^unclassified ",
  "^uncultured ",
  " sp\\.$",
  " cf\\. ",
  " aff\\. ",
  "metagenome",
  "enrichment culture",
  "^Candidatus "
)


#' Download and extract NCBI taxdump
#'
#' @param dest Character. Destination directory.
#' @param verbose Logical.
#' @return Path to the extraction directory.
#' @export
download_ncbi <- function(dest = tempdir(), verbose = TRUE) {
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)

  if (verbose) message("Downloading NCBI taxonomy dump (~141 MB)...")
  gz_path <- download_curl_file(.ncbi_url, dest, "new_taxdump.tar.gz")

  if (verbose) message("Extracting...")
  utils::untar(gz_path, exdir = dest)

  unlink(gz_path)
  dest
}


#' Read a pipe-delimited NCBI .dmp file
#'
#' @param path Character. Path to the .dmp file.
#' @param col_names Character vector of column names.
#' @return A data.frame.
#' @export
read_dmp <- function(path, col_names) {
  # Fields end in "\t|\t" and rows in "\t|", so split at the tabs every second
  # column is a field.
  df <- data.table::fread(path, sep = "\t", header = FALSE, quote = "",
                          colClasses = "character", na.strings = NULL,
                          encoding = "UTF-8", showProgress = FALSE,
                          data.table = FALSE)
  df <- df[, seq(1L, ncol(df), by = 2L), drop = FALSE]
  names(df) <- col_names[seq_len(ncol(df))]
  df
}


#' Epithets of an NCBI name
#'
#' NCBI names can carry an authorship, a strain or a vernacular ("Tobacco mosaic
#' virus"). Epithets are read only from a name that opens with its genus, or with
#' a genus in brackets, NCBI's mark for a species placed elsewhere, and only from the run of lower-case words, rank markers and hybrid signs that
#' follows it.
#' @noRd
.ncbi_epithets <- function(name, rank, genus) {
  bare <- gsub("[][]", "", name)
  latin <- !is.na(genus) & rank %in% .below_genus_ranks &
    startsWith(bare, paste0(genus, " ")) |
    rank %in% .below_genus_ranks & grepl("^\\[[A-Z][a-z-]+\\] ", name)
  bare <- sub(paste0("^(\\S+(?: (?:[xX]|\u00d7|\\([A-Z][a-z]+\\)|[a-z]+\\.|",
                     "[a-z][a-z-]+)(?![^ ]))*).*$"), "\\1", bare, perl = TRUE)
  parts <- rank_epithets(bare, rank, genus)
  lapply(parts, function(x) {
    ifelse(latin & grepl("^[a-z][a-z-]+$", x), x, NA_character_)
  })
}


#' Read and normalize the NCBI taxonomy dump
#'
#' @param dump_dir Character. Path to the extracted taxdump directory.
#' @param verbose Logical.
#' @return A normalized data.frame ready for [precompute_backbone()].
#' @export
read_ncbi <- function(dump_dir, verbose = TRUE) {
  if (verbose) message("Reading names.dmp...")
  names_df <- read_dmp(
    file.path(dump_dir, "names.dmp"),
    c("tax_id", "name", "unique_name", "name_class")
  )
  if (verbose) message(sprintf("  %s name records",
                               format(nrow(names_df), big.mark = ",")))

  sci_names <- names_df[names_df$name_class == "scientific name", ]
  syn_names <- names_df[names_df$name_class == "synonym", ]

  if (verbose) message("Reading nodes.dmp...")
  nodes_cols <- c("tax_id", "parent_id", "rank", "embl_code", "division_id",
                  "inherited_div", "genetic_code_id", "inherited_gc",
                  "mito_gc_id", "inherited_mgc", "genbank_hidden",
                  "hidden_subtree", "comments", "plastid_gc_id",
                  "inherited_pgc", "specified_species", "hydrogenosome_gc_id",
                  "inherited_hgc")
  nodes_df <- read_dmp(file.path(dump_dir, "nodes.dmp"), nodes_cols)
  nodes_df <- nodes_df[, c("tax_id", "parent_id", "rank")]

  if (verbose) message("Joining names with nodes...")
  df <- merge(sci_names[, c("tax_id", "name")], nodes_df, by = "tax_id")

  if (verbose) message("Walking hierarchy for family/genus/kingdom...")
  df$id <- df$tax_id
  df <- resolve_hierarchy(df, target_ranks = c("family", "genus", "kingdom"))

  if (verbose) message("Filtering by rank...")
  n_before <- nrow(df)
  df <- df[df$rank %in% .ncbi_keep_ranks, ]
  if (verbose) message(sprintf("  Kept %s of %s (rank filter)",
                               format(nrow(df), big.mark = ","),
                               format(n_before, big.mark = ",")))

  if (verbose) message("Filtering noise (environmental, unclassified, ...)...")
  skip_regex <- paste(.ncbi_skip_patterns, collapse = "|")
  noise <- grepl(skip_regex, df$name, perl = TRUE)
  df <- df[!noise, ]
  if (verbose) message(sprintf("  Kept %s rows after noise filter",
                               format(nrow(df), big.mark = ",")))

  if (verbose) message("Adding synonyms...")
  syn_filtered <- syn_names[syn_names$tax_id %in% df$tax_id, ]
  if (nrow(syn_filtered) > 0L) {
    syn_rows <- df[match(syn_filtered$tax_id, df$tax_id), ]
    syn_rows$tax_id <- paste0(syn_filtered$tax_id, "_syn_",
                              seq_len(nrow(syn_filtered)))
    syn_rows$name <- syn_filtered$name
    syn_rows$accepted_id <- syn_filtered$tax_id
    syn_rows$resolved_genus <- synonym_genus(
      syn_rows$name, syn_rows$rank, syn_rows$resolved_genus)
    df$accepted_id <- rep(NA_character_, nrow(df))
    df <- rbind(df, syn_rows)
  } else {
    df$accepted_id <- rep(NA_character_, nrow(df))
  }

  epithets <- .ncbi_epithets(df$name, df$rank, df$resolved_genus)
  df$specific_epithet <- epithets$specific
  df$infraspecific_epithet <- epithets$infraspecific

  if (verbose) message("Normalizing to unified schema...")
  df$taxonomic_status <- ifelse(
    !is.na(df$accepted_id) & nzchar(df$accepted_id),
    "SYNONYM",
    "ACCEPTED"
  )
  df$accepted_name_usage_id <- df$accepted_id

  col_map <- list(
    taxon_id                = "tax_id",
    canonical_name          = "name",
    taxon_rank              = "rank",
    taxonomic_status        = "taxonomic_status",
    accepted_name_usage_id  = "accepted_name_usage_id",
    family                  = "resolved_family",
    genus                   = "resolved_genus",
    specific_epithet        = "specific_epithet",
    infraspecific_epithet   = "infraspecific_epithet"
  )

  extra_cols <- list(
    kingdom = "resolved_kingdom"
  )

  normalize_backbone(df, col_map, extra_cols)
}


#' Build the NCBI backbone .vtr
#'
#' @param output_dir Character.
#' @param version Character or NULL.
#' @param verbose Logical.
#' @return Path to the .vtr file (invisibly).
#' @export
build_ncbi <- function(output_dir = "output/ncbi", version = NULL,
                       verbose = TRUE) {
  release <- last_modified_release(.ncbi_url)
  if (is.null(version)) version <- release$version

  tmp <- tempfile("ncbi_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  dump_dir <- download_ncbi(dest = tmp, verbose = verbose)
  df <- read_ncbi(dump_dir, verbose = verbose)

  if (verbose) message("Precomputing keys and embedding synonyms...")
  df <- precompute_backbone(df)

  vtr_path <- file.path(output_dir, "ncbi.vtr")
  build_vtr(df, vtr_path, "ncbi", version, .ncbi_url, release$date)

  invisible(vtr_path)
}
