# Lineage is read on the whole tree of a source, and epithets only from names
# at a rank that has them.

test_that("resolve_hierarchy stops at a root that is its own parent", {
  df <- data.frame(id = c("1", "2", "3"), parent_id = c("1", "1", "2"),
                   rank = c("no rank", "genus", "species"),
                   name = c("root", "Poa", "Poa annua"))
  out <- resolve_hierarchy(df)
  expect_equal(out$resolved_genus, c(NA, "Poa", "Poa"))
  expect_true(all(is.na(out$resolved_family)))
})

test_that("resolve_hierarchy reaches a family above a long chain of clades", {
  n <- 40L
  df <- data.frame(id = as.character(seq_len(n)),
                   parent_id = as.character(c(NA, seq_len(n - 1L))),
                   rank = c("family", rep("clade", n - 2L), "species"),
                   name = c("Poaceae", rep("clade", n - 2L), "Poa annua"))
  expect_equal(resolve_hierarchy(df)$resolved_family[n], "Poaceae")
})

test_that("rank_epithets gives epithets only to ranks that have them", {
  name <- c("Poa sect. Ochlopoa", "Abaris (Abaridius)", "Poa annua",
            "Poa annua subsp. exilis", "Larus fuscus graellsii",
            "Achillea millefolium aggr.", "Potamogeton \u00d7 salicifolius",
            "Aeromonas sp. E1")
  rank <- c("Section", "subgenus", "SPECIES", "subspecies", "Subspecies",
            "species aggregate", "species", "species")
  ep <- rank_epithets(name, rank)
  expect_equal(ep$specific, c(NA, NA, "annua", "annua", "fuscus",
                              "millefolium", "salicifolius", NA))
  expect_equal(ep$infraspecific, c(NA, NA, NA, "exilis", "graellsii", NA, NA,
                                   NA))
})

test_that("a nothogenus with a free-standing sign is not read as an epithet", {
  parts <- split_scientific_name("\u00d7 Abacopterella \u00d7 altifrons")
  expect_equal(parts$genus, "\u00d7 Abacopterella")
  expect_equal(parts$specific, "altifrons")
})

test_that("read_ncbi reads the lineage through nodes it leaves out", {
  dir <- withr::local_tempdir()
  dmp <- function(rows, file) {
    writeLines(paste0(vapply(rows, paste, character(1L), collapse = "\t|\t"),
                      "\t|"), file.path(dir, file))
  }
  dmp(list(
    c(1, "root", "", "scientific name"),
    c(2, "Fungi", "", "scientific name"),
    c(3, "Ophiostomataceae", "", "scientific name"),
    c(4, "unclassified Ophiostomataceae", "", "scientific name"),
    c(5, "Sporothrix", "", "scientific name"),
    c(6, "Sporothrix pallida complex", "", "scientific name"),
    c(7, "Sporothrix pallida", "", "scientific name"),
    c(7, "Sporotrichum pallidum Tubaki", "", "synonym"),
    c(8, "Tobacco mosaic virus", "", "scientific name")
  ), "names.dmp")
  node <- function(id, parent, rank) c(id, parent, rank, rep("", 15))
  dmp(list(
    node(1, 1, "no rank"), node(2, 1, "kingdom"), node(3, 2, "family"),
    node(4, 3, "no rank"), node(5, 4, "genus"), node(6, 5, "species group"),
    node(7, 6, "species"), node(8, 1, "species")
  ), "nodes.dmp")

  out <- read_ncbi(dir, verbose = FALSE)
  sp <- out[out$canonical_name == "Sporothrix pallida", ]
  expect_equal(sp$family, "Ophiostomataceae")
  expect_equal(sp$genus, "Sporothrix")
  expect_equal(sp$kingdom, "Fungi")
  expect_equal(sp$specific_epithet, "pallida")

  syn <- out[out$taxonomic_status == "SYNONYM", ]
  expect_equal(syn$genus, "Sporotrichum")
  expect_equal(syn$family, "Ophiostomataceae")
  expect_equal(syn$specific_epithet, "pallidum")
  expect_true(is.na(syn$infraspecific_epithet))

  virus <- out[out$canonical_name == "Tobacco mosaic virus", ]
  expect_true(is.na(virus$specific_epithet))
  expect_false("root" %in% out$canonical_name)
})

test_that("read_ott reads the lineage through nodes it leaves out", {
  dir <- withr::local_tempdir()
  utils::write.table(data.frame(
    uid = 1:5, parent_uid = c(NA, 1:4),
    name = c("Plantae", "Poaceae", "hidden Poa group", "Poa",
             "Poa annua exilis"),
    rank = c("kingdom", "family", "no rank", "genus", "subspecies"),
    sourceinfo = "silva:A1/#1,ncbi:11,gbif:22,ncbi:33", uniqname = "",
    flags = c("", "", "incertae_sedis,hidden", "", "sibling_higher")
  ), file.path(dir, "taxonomy.tsv"), sep = "\t", quote = FALSE,
  row.names = FALSE, na = "")
  out <- read_ott(dir, verbose = FALSE)
  leaf <- out[out$canonical_name == "Poa annua exilis", ]
  expect_equal(leaf$family, "Poaceae")
  expect_equal(leaf$kingdom, "Plantae")
  expect_equal(leaf$specific_epithet, "annua")
  expect_equal(leaf$infraspecific_epithet, "exilis")
  expect_false(any(grepl("hidden", out$canonical_name)))
  expect_equal(leaf$gbif_id, "22")
  expect_equal(leaf$ncbi_id, "11")
  expect_true(is.na(leaf$worms_id))
})

test_that("read_colxr reads an export without classification columns", {
  f <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(
    paste("dwc:taxonID", "dwc:parentNameUsageID", "dwc:acceptedNameUsageID",
          "dwc:taxonomicStatus", "dwc:taxonRank", "dwc:scientificName",
          "dwc:scientificNameAuthorship", "dwc:genericName",
          "dwc:specificEpithet", "dwc:infraspecificEpithet", sep = "\t"),
    "K\t\t\taccepted\tkingdom\tPlantae\t\t\t\t",
    "F\tK\t\taccepted\tfamily\tPoaceae\t\t\t\t",
    "G\tF\t\taccepted\tgenus\tPoa [sic]\t\tPoa\t\t",
    "S\tG\t\taccepted\tspecies\tPoa annua L. sensu auct.\tL.\tPoa\tannua\t"
  ), f)
  out <- read_colxr(f, verbose = FALSE)
  sp <- out[out$taxon_id == "S", ]
  expect_equal(sp$canonical_name, "Poa annua")
  expect_equal(sp$family, "Poaceae")
  expect_equal(sp$specific_epithet, "annua")
  expect_true(is.na(out$specific_epithet[out$taxon_id == "G"]))
})

test_that("read_worms stores the infraspecific epithet without its marker", {
  skip_if_not_installed("data.table")
  dir <- withr::local_tempdir()
  utils::write.table(data.frame(
    taxonID = c("1", "2"),
    scientificName = c("Aaptos aaptos var. nigra", "Aaptos aaptos"),
    scientificNameAuthorship = "", taxonRank = c("variety", "species"),
    taxonomicStatus = "accepted", acceptedNameUsageID = c("1", "2"),
    family = "Suberitidae", genus = "Aaptos", specificEpithet = "aaptos",
    infraspecificEpithet = c("var. nigra", ""), kingdom = "Animalia"
  ), file.path(dir, "Taxon.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
  out <- read_worms(dir, verbose = FALSE)
  expect_equal(out$infraspecific_epithet[out$taxon_id == "1"], "nigra")
  expect_false("var. nigra" %in% out$infraspecific_epithet)
})

test_that("read_itis gives a subgenus no epithet and a synonym its genus", {
  skip_if_not_installed("RSQLite")
  db <- withr::local_tempfile(fileext = ".sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbWriteTable(con, "taxonomic_units", data.frame(
    tsn = 1:6,
    complete_name = c("Abaris", "Abaris (Abaridius)", "Abaris aenea",
                      "Feronia aenea", "Abaris (Abaridius) picipes",
                      "Abaris aenea ssp. aenea var. minor"),
    rank_id = c(180L, 190L, 220L, 220L, 220L, 240L),
    name_usage = c("valid", "valid", "valid", "invalid", "valid", "valid"),
    parent_tsn = c(0L, 1L, 1L, 0L, 2L, 3L),
    unit_name1 = c("Abaris", "Abaris", "Abaris", "Feronia", "Abaris", "Abaris"),
    unit_name2 = c(NA, "(Abaridius)", "aenea", "aenea", "(Abaridius)", "aenea"),
    unit_name3 = c(NA, NA, NA, "", "picipes", "aenea"),
    unit_name4 = c(NA, NA, NA, NA, NA, "minor"),
    taxon_author_id = 0L, kingdom_id = 5L))
  DBI::dbWriteTable(con, "taxon_unit_types", data.frame(
    rank_id = c(180L, 190L, 220L, 240L), kingdom_id = 5L,
    rank_name = c("Genus", "Subgenus", "Species", "Variety")))
  DBI::dbWriteTable(con, "taxon_authors_lkp", data.frame(
    taxon_author_id = 0L, taxon_author = ""))
  DBI::dbWriteTable(con, "synonym_links", data.frame(
    tsn = 4L, tsn_accepted = 3L))
  DBI::dbDisconnect(con)
  out <- read_itis(db, verbose = FALSE)
  expect_equal(out$specific_epithet,
               c(NA, NA, "aenea", "aenea", "picipes", "aenea"))
  expect_equal(out$infraspecific_epithet, c(rep(NA, 5L), "minor"))
  expect_equal(out$genus, c("Abaris", "Abaris", "Abaris", "Feronia", "Abaris",
                            "Abaris"))
})

test_that(".ncbi_epithets and synonym_genus read the forms NCBI writes", {
  name <- c("Terebratalia xanthica", "[Candida] wancherniae",
            "Festuca X loliacea", "Pinctada birnavirus",
            "Sporothrix schenckii var. luriei Ajello & Kaplan",
            "Aeromonas sp. E1")
  rank <- c("species", "species", "species", "species", "varietas", "species")
  genus <- c("Terebratalia", "Metschnikowia", "Festuca", NA, "Sporothrix",
             "Aeromonas")
  ep <- .ncbi_epithets(name, rank, genus)
  expect_equal(ep$infraspecific, c(NA, NA, NA, NA, "luriei", NA))
  expect_equal(ep$specific, c("xanthica", "wancherniae", "loliacea", NA,
                              "schenckii", NA))

  expect_equal(
    synonym_genus(c("Lycaena (Tharsalea) euphratica",
                    "Halobacterium marismortui", "human", "Primate astrovirus"),
                  rep("species", 4L), rep("Accepted", 4L)),
    c("Lycaena", "Halobacterium", "Accepted", "Accepted"))
})
