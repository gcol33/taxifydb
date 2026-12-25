# Shared schema normalization for taxify backbone builds.
#
# Each backend downloads raw data in different formats (SQLite, TSV, pipe-
# delimited). This module normalizes them to a unified Darwin Core-like schema
# suitable for the taxify matching engine:
#
#   taxon_id, canonical_name, taxon_rank, taxonomic_status,
#   accepted_name_usage_id, family, genus, specific_epithet,
#   authorship, infraspecific_epithet
#
# Precomputed keys and embedded synonym info are added by precompute.R.

# Infraspecific rank connecting terms, as written in a rendered botanical name.
# Shared by the backbones that parse infraspecific names out of a rendered
# string (Euro+Med) or reconstruct one that a source dropped (GBIF, #45).
.infraspecific_markers <- c("subsp.", "var.", "f.", "nothosubsp.", "subvar.",
                            "convar.", "proles", "race", "grex", "subf.",
                            "nothovar.", "nothof.")

# Source columns that carry a name's publication, under the one unified name
# taxify's pick reads. WFO and COL write the Darwin Core `namePublishedIn`,
# WCVP `first_published`, a ChecklistBank export also `namePublishedInYear`.
.publication_aliases <- c(namePublishedIn     = "name_published_in",
                          first_published     = "name_published_in",
                          namePublishedInYear = "year")

#' Year in a publication reference
#'
#' The year a reference gives for the publication itself, between 1500 and the
#' current year. A reference also carries numbers of the same shape (pages,
#' plates, volumes, the year a journal volume covers), so the year is taken from
#' where a citation writes it:
#'
#' 1. the actual date where a parenthesis sets it apart from the nominal one
#'    ("(1933 publ. 1934)" is 1934), a name dating from its effective
#'    publication (ICN Art. 31.1);
#' 2. the first parenthesis that opens with a year ("Sp. Pl., ed. 4, 3: 1706
#'    (1803)" is 1803);
#' 3. a year that ends the reference ("Bot. Mag. 39: t. 1627. 1814");
#' 4. the first four-digit year standing on its own.
#'
#' A range gives its first year. A number after "t." or "p." is a plate or a
#' page, and so is one after a colon unless it ends the reference ("Nuytsia 34:
#' 2023"). A parenthesis attached to a volume number holds an issue. In a
#' reference listing several publications separated by semicolons, the first one
#' that has a year decides.
#'
#' @param ref Character vector of publication references.
#' @return Integer vector, `NA` where the reference names no year.
#' @noRd
reference_year <- function(ref) {
  # Non-ASCII bytes carry no date information; replacing them keeps the match
  # independent of the encoding a source declares.
  ref <- iconv(enc2utf8(as.character(ref)), "UTF-8", "ASCII", sub = "-")
  first <- sub(";.*$", "", ref)
  out <- .cited_year(first)
  rest <- which(is.na(out) & !is.na(ref) & first != ref)
  out[rest] <- .cited_year(ref[rest])
  out
}

#' Year of a single citation, by the rules of [reference_year()]
#' @noRd
.cited_year <- function(ref) {
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  any_year <- sprintf("(?:1[5-9][0-9]{2}|%s)",
                      paste(seq(2000L, this_year), collapse = "|"))
  year <- paste0("(", any_year, ")")
  alone <- "(?<![0-9A-Za-z])(?<!\\bt\\. )(?<!\\bt\\.)(?<![ (]p\\. )(?<![ (]pp\\. )"
  opening <- "(?<![0-9A-Za-z])\\([^()0-9A-Za-z]{0,3}"
  patterns <- c(
    paste0(opening, any_year, "[^()]{0,12}?publ\\.? ?", year),
    # One digit may follow the year here: a superscript footnote or edition
    # mark flattened into it ("(19332)").
    paste0(opening, year, "(?![0-9]{2})"),
    paste0(alone, year, "[a-z]?(?:[-/]{1,3}[0-9]{2,4})?[^0-9A-Za-z]*$"),
    paste0(alone, "(?<!:)(?<!: )", year, "(?![0-9])")
  )

  out <- rep(NA_integer_, length(ref))
  for (pat in patterns) {
    todo <- which(is.na(out) & !is.na(ref))
    m <- regexpr(pat, ref[todo], perl = TRUE)
    start <- attr(m, "capture.start")[, 1L]
    hit <- which(m > 0L)
    out[todo[hit]] <- as.integer(substr(ref[todo[hit]], start[hit],
                                        start[hit] + 3L))
  }
  out
}

#' Normalize a raw backbone data.frame to the unified schema
#'
#' Renames source-specific columns to canonical names and ensures consistent
#' types and formatting (uppercase ranks/statuses, trimmed whitespace, etc.).
#'
#' @param df The raw data.frame from a backend's download/parse step.
#' @param col_map A named list mapping canonical names to source column names:
#'   `taxon_id`, `canonical_name`, `taxon_rank`, `taxonomic_status`,
#'   `accepted_name_usage_id`, `family`, `genus`, `specific_epithet`,
#'   `authorship`, `infraspecific_epithet`, and, for a source that links a
#'   combination to its basionym, `original_name_usage_id` (the basionym's
#'   `taxon_id`, read by taxify to place an unplaced combination).
#' @param extra_cols Optional named list of additional columns to keep
#'   (`canonical_name = source_name`).
#' @return A data.frame with standardized column names and formatting.
#' @export
normalize_backbone <- function(df, col_map, extra_cols = NULL) {
  required <- c("taxon_id", "canonical_name", "taxon_rank",
                "taxonomic_status", "accepted_name_usage_id",
                "family", "genus", "specific_epithet")

  missing <- setdiff(required, names(col_map))
  if (length(missing) > 0L) {
    stop(sprintf("col_map missing required entries: %s",
                 paste(missing, collapse = ", ")))
  }

  n <- nrow(df)
  all_cols <- c(col_map, extra_cols)
  alias <- names(all_cols) %in% names(.publication_aliases)
  names(all_cols)[alias] <- .publication_aliases[names(all_cols)[alias]]

  col_list <- lapply(names(all_cols), function(canon_name) {
    src_name <- all_cols[[canon_name]]
    if (src_name %in% names(df)) df[[src_name]] else rep(NA_character_, n)
  })
  names(col_list) <- names(all_cols)
  out <- as.data.frame(col_list, stringsAsFactors = FALSE)

  if (!"authorship" %in% names(out)) {
    out$authorship <- rep(NA_character_, n)
  }
  if (!"infraspecific_epithet" %in% names(out)) {
    out$infraspecific_epithet <- rep(NA_character_, n)
  }

  out$taxon_rank <- toupper(trimws(out$taxon_rank))
  out$taxonomic_status <- toupper(trimws(out$taxonomic_status))

  text_cols <- c("canonical_name", "family", "genus", "specific_epithet",
                 "authorship", "infraspecific_epithet")
  for (col in text_cols) {
    if (col %in% names(out)) {
      out[[col]] <- trimws(out[[col]])
      out[[col]] <- ifelse(nzchar(out[[col]]), out[[col]], NA_character_)
    }
  }

  out$canonical_name <- drop_infrageneric(out$canonical_name, out$genus)

  # A publication year as an integer, from the source's own year where it has
  # one and from the reference otherwise.
  if ("name_published_in" %in% names(out) || "year" %in% names(out)) {
    yr <- if ("year" %in% names(out)) {
      suppressWarnings(as.integer(substr(as.character(out$year), 1L, 4L)))
    } else {
      rep(NA_integer_, n)
    }
    if ("name_published_in" %in% names(out)) {
      need <- is.na(yr)
      yr[need] <- reference_year(out$name_published_in[need])
    }
    out$year <- yr
  }

  out
}


#' The genus a scientific name is anchored on
#'
#' A supplied genus is the anchor only when the name actually starts with it;
#' otherwise the first word of the name is.
#'
#' @param name Character vector of whitespace-normalized names.
#' @param genus Character vector of known genus names, or `NULL`.
#' @return Character vector the length of `name`.
#' @noRd
genus_anchor <- function(name, genus = NULL) {
  # A free-standing hybrid sign in front of a nothogenus belongs to it.
  first <- ifelse(is.na(name), NA_character_,
                  sub("^((?:\u00d7 )?[^ ]*).*$", "\\1", name, perl = TRUE))
  if (is.null(genus)) return(first)
  g <- trimws(genus)
  g[!is.na(g) & !nzchar(g)] <- NA_character_
  usable <- !is.na(g) & !is.na(name) &
    (name == g | startsWith(name, paste0(g, " ")))
  ifelse(usable, g, first)
}


#' Locate the infrageneric group of a scientific name
#'
#' The zoological code writes a subgenus in parentheses between the genus and
#' the specific epithet (`Camponotus (Camponotus) herculeanus`), and a subgenus
#' name itself as the genus followed by that group (`Aaleniella
#' (Danocythere)`). The group is one word, possibly abbreviated (`(L.)`), so a
#' parenthesis holding a space, a comma or a digit is an authorship
#' (`Valencia (Quatrefages, 1846)`) and is not taken for one.
#'
#' @param name Character vector of whitespace-normalized names.
#' @param genus Character vector of known genus names, or `NULL`.
#' @return A list of `anchor` (the genus the name opens with) and `after` (the
#'   text following the group, `""` when the group ends the name, `NA` when the
#'   name carries no group).
#' @noRd
infrageneric_group <- function(name, genus = NULL) {
  # A block read with every value missing arrives as logical.
  name <- as.character(name)
  if (!is.null(genus)) genus <- as.character(genus)
  anchor <- genus_anchor(name, genus)
  after <- rep(NA_character_, length(name))
  lead <- paste0(anchor, " (")
  hit <- which(!is.na(anchor) & !is.na(name) & startsWith(name, lead))
  if (length(hit) > 0L) {
    rest  <- substring(name[hit], nchar(lead[hit]) + 1L)
    close <- regexpr(")", rest, fixed = TRUE)
    inner <- substring(rest, 1L, close - 1L)
    tail  <- substring(rest, close + 1L)
    ok <- close > 1L & !grepl("[ ,0-9(]", inner) &
      (!nzchar(tail) | startsWith(tail, " "))
    after[hit[ok]] <- trimws(tail[ok])
  }
  list(anchor = anchor, after = after)
}


#' Remove the subgenus from a species-group name
#'
#' A species keyed as `Camponotus (Camponotus) herculeanus` has no exact match
#' for the binomial a user writes, and a synonym pointing at it carries the
#' parenthesis into `accepted_name`, where every species-grain enrichment join
#' misses it. The group is dropped only when an epithet follows it, so a
#' subgenus keeps its own name. A name can carry more than one group (WoRMS
#' writes `Thoracostoma (Pseudocella) (Corythostoma) filipjevi`), so groups are
#' removed until none is left before the epithet.
#'
#' @param name Character vector of names.
#' @param genus Character vector of known genus names, or `NULL`.
#' @return `name` with the infrageneric groups removed from species-group names.
#' @noRd
drop_infrageneric <- function(name, genus = NULL) {
  repeat {
    grp <- infrageneric_group(name, genus)
    drop <- which(!is.na(grp$after) & nzchar(grp$after))
    if (length(drop) == 0L) break
    name[drop] <- paste(grp$anchor[drop], grp$after[drop])
  }
  name
}


#' Resolve family/genus by walking a parent-child hierarchy
#'
#' Many backends (ITIS, NCBI, OTT) store taxonomy as a parent-child tree
#' without explicit family/genus columns. This function walks up the tree
#' to find the nearest ancestor at each target rank.
#'
#' @param df A data.frame with columns `id`, `parent_id`, `rank`, `name`.
#' @param target_ranks Character vector of ranks to resolve (e.g.,
#'   `c("family", "genus")`).
#' @param max_depth Maximum number of hops. The walk ends earlier once no row
#'   has an ancestor left to visit.
#' @return The input data.frame with one new column `resolved_<rank>` per target
#'   rank, containing the resolved ancestor name at that rank.
#' @export
resolve_hierarchy <- function(df, target_ranks = c("family", "genus"),
                              max_depth = 100L) {
  # A root that names itself as its parent ends the walk.
  parent_row <- match(df$parent_id, df$id)
  parent_row[which(parent_row == seq_along(parent_row))] <- NA_integer_
  # An ancestor without a rank is no match, whatever rank is looked for.
  row_rank <- match(tolower(df$rank), target_ranks)

  for (k in seq_along(target_ranks)) {
    resolved <- ifelse(row_rank %in% k, df$name, NA_character_)

    # Rows still looking for an ancestor at this rank, and the ancestor each one
    # has climbed to.
    open <- which(is.na(resolved) & !is.na(parent_row))
    at   <- parent_row[open]
    for (depth in seq_len(max_depth)) {
      if (length(open) == 0L) break
      hit <- row_rank[at] %in% k
      resolved[open[hit]] <- df$name[at[hit]]
      up   <- parent_row[at]
      stay <- !hit & !is.na(up)
      open <- open[stay]
      at   <- up[stay]
    }
    df[[paste0("resolved_", target_ranks[k])]] <- resolved
  }

  df
}


#' Split a scientific name into genus and epithets
#'
#' Several sources publish a name without the parsed parts the unified schema
#' carries, so the genus, specific epithet and infraspecific epithet are taken
#' from the name itself.
#'
#' When `genus` is supplied and the name begins with it, the split is anchored
#' there; otherwise the first word of the name is taken as the genus. Anchoring
#' on a known genus rather than on a rank vocabulary means a rank spelling this
#' function has never seen still resolves, and it keeps a two-word genus from
#' being read as a binomial.
#'
#' The infraspecific epithet is the last word following the specific epithet,
#' so a name carrying a rank marker (`Poa annua subsp. exilis`) and a bare
#' trinomial (`Larus fuscus graellsii`) both resolve to the epithet itself. A
#' free-standing hybrid sign (or the letter x in its place) is dropped rather than read as an
#' epithet, and so is a subgenus in parentheses after the genus.
#'
#' The caller decides which rows to apply this to: a name above genus rank
#' still returns its first word as `genus`, so a source that stores family and
#' order rows in the same table gates on rank itself.
#'
#' @param name Character vector of scientific names.
#' @param genus Character vector of known genus names (same length as `name`),
#'   or `NULL` to take the genus from the name.
#' @return A list of three character vectors: `genus`, `specific` and
#'   `infraspecific`, each the length of `name`. Absent parts are `NA`.
#' @export
#' @examples
#' split_scientific_name("Poa annua subsp. exilis")
#' split_scientific_name("Larus fuscus graellsii")
#' split_scientific_name("Quercus", genus = "Quercus")
split_scientific_name <- function(name, genus = NULL) {
  n <- gsub("\\s+", " ", trimws(name))
  n[!is.na(n) & !nzchar(n)] <- NA_character_

  n <- drop_infrageneric(n, genus)
  grp <- infrageneric_group(n, genus)
  g <- grp$anchor

  rest <- ifelse(is.na(g) | is.na(n) | n == g, NA_character_,
                 substring(n, nchar(g) + 2L))
  rest <- ifelse(is.na(grp$after), rest, grp$after)

  rest <- gsub("(^| )[xX\u00d7](?= )", "", rest, perl = TRUE)
  rest <- trimws(gsub("\\s+", " ", rest))
  rest[!is.na(rest) & !nzchar(rest)] <- NA_character_

  specific <- ifelse(is.na(rest), NA_character_, sub(" .*$", "", rest))

  # Counting spaces is the cheap vectorized way to ask whether anything follows
  # the specific epithet.
  extra <- ifelse(is.na(rest), 0L,
                  nchar(rest) - nchar(gsub(" ", "", rest, fixed = TRUE)))
  infraspecific <- ifelse(!is.na(rest) & extra >= 1L,
                          sub("^.* ", "", rest), NA_character_)

  list(genus = g, specific = specific, infraspecific = infraspecific)
}


#' Epithets of a name, for the ranks that have them
#'
#' [split_scientific_name()] reads any second word as an epithet, so a table
#' holding every rank needs its answer limited: a name at genus rank or above
#' has no epithet, and a name at species rank has no infraspecific one. A rank
#' that says neither (`unranked`) keeps what its name shows. Open nomenclature
#' ("Aeromonas sp. E1", "Mus aff. lasiuro") names no species and has no epithet.
#'
#' @param name Character vector of names without authorship.
#' @param rank Character vector of ranks, any case.
#' @param genus Character vector of known genus names, or `NULL`.
#' @return A list of `specific` and `infraspecific`, each the length of `name`.
#' @noRd
rank_epithets <- function(name, rank, genus = NULL) {
  rank <- tolower(trimws(rank))
  uninomial <- grepl(paste0("kingdom|phylum|division|class|order|famil|tribe|",
                            "gen(us|er)|section|series|domain|realm|cohort|",
                            "clade"), rank)
  species <- grepl("^(species|coll\\.|aggr)", rank)
  parts <- split_scientific_name(
    sub(" (agg|aggr|coll)\\.$", "", name), genus)
  open <- parts$specific %in% c("sp.", "spp.", "cf.", "aff.")
  parts$specific[uninomial | open] <- NA_character_
  parts$infraspecific[uninomial | species | open] <- NA_character_
  parts[c("specific", "infraspecific")]
}


# Ranks below genus in the tree-shaped sources (NCBI, OTT)
.below_genus_ranks <- c("species", "subspecies", "varietas", "variety",
                        "forma", "infraspecies")


#' Genus of a synonym in a tree-shaped source
#'
#' A synonym stands in the genus its own name opens with, which is often not the
#' genus of the accepted name it hangs from. A name that does not open with a
#' genus ("human", "Tobacco mosaic virus") keeps the one given.
#'
#' @param name,rank,genus Character vectors of equal length; `rank` in lower
#'   case.
#' @return Character vector of genus names.
#' @noRd
synonym_genus <- function(name, rank, genus) {
  own <- rank %in% .below_genus_ranks &
    grepl("^\\[?[A-Z][a-z-]+\\]?( \\([^)]*\\))* [a-z][a-z-]+( |$)", name) &
    !grepl("(virus|viroid|phage| bacterium| archaeon)( |$)", name)
  genus[own] <- gsub("[][]", "", sub(" .*$", "", name[own]))
  is_genus <- rank %in% "genus"
  genus[is_genus] <- sub(" .*$", "", name[is_genus])
  genus
}
