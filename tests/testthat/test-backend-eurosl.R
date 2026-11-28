# EuroSL reader: status, misapplied usages, hierarchy, aggregates, IDs.

# A miniature EuroSL release with the two tables the real file carries. Rows:
# the Plantae root, a family, a genus, an aggregate and its species, a synonym
# of that species, a doubtful accepted species, the self-parented Lichens root
# with one lichen genus and species, a misapplied lichen synonym (`sensu` not
# negated), a synonym that excludes a misapplication (`non sensu`), an
# accepted lichen concept named in a misapplied sense, and a synonym at
# section rank.
.write_eurosl_sample <- function(path) {
  rows <- data.frame(
    group = c("V", "V", "V", "V", "V", "V", "V", "L", "L", "L", "L", "L", "L",
              "V"),
    TaxonUsageID = c("P", "F", "G", "AG", "S", "SY", "D", "LI", "LG", "LS",
                     "MIS", "NON", "AUC", "SEC"),
    TaxonName = c("Plantae", "Compositae", "Achillea",
                  "Achillea millefolium agg.", "Achillea millefolium",
                  "Achillea lanulosa", "Achillea dubia", "Lichens",
                  "Verrucaria", "Verrucaria aethiobola",
                  "Verrucaria laevata sensu", "Verrucaria laevata",
                  "Verrucaria concinna sensu", "Ptarmica sect. Ptarmica"),
    NameAuthor = c(NA, "Giseke", "L.", NA, "L.", "Nutt.", "Nicotra", NA,
                   "Schrad.", "Wahlenb.", "Koerb. non Ach. nec auct.",
                   "Ach. non sensu Koerb.", "Schaer.", NA),
    status = c("Accepted", "Accepted", "Accepted", "Accepted", "Accepted",
               "Synonym", "Accepted", "Accepted", "Accepted", "Accepted",
               "Synonym", "Synonym", "Accepted", "Synonym"),
    TaxonConceptID = c("P", "F", "G", "AG", "S", "S", "D", "LI", "LG", "LS",
                       "LS", "LS", "AUC", "G"),
    TaxonRank = c("taxon root", "Family", "Genus", "Aggregate", "Species",
                  "Species", "Species", "taxon root", "Genus", "Species",
                  "Species", "Species", "Species", "Section"),
    parentTaxonID = c(NA, "P", "F", "G", "AG", NA, "G", "LI", "LI", "LG",
                      NA, NA, "LG", NA),
    doubt = c(0L, 0L, 0L, 0L, 0L, 0L, 1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L),
    AccordingTo = "test",
    secName = "test",
    UUID = paste0("uuid-", c("P", "F", "G", "AG", "S", "SY", "D", "LI", "LG",
                             "LS", "MIS", "NON", "AUC", "SEC")),
    stringsAsFactors = FALSE
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "EuroSL", rows)
  DBI::dbWriteTable(con, "Version",
                    data.frame(`Sys.Date..` = "2026-11-24", check.names = FALSE))
}

eurosl_sample <- function() {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  path <- withr::local_tempfile(fileext = ".sqlite", .local_envir = parent.frame())
  .write_eurosl_sample(path)
  read_eurosl(path, verbose = FALSE)
}

test_that("read_eurosl records the release date and keys rows on the UUID", {
  out <- eurosl_sample()
  expect_identical(attr(out, "release"), "2026-11-24")
  expect_true(all(startsWith(out$taxon_id, "uuid-")))
  row <- out[out$canonical_name == "Achillea millefolium", ]
  expect_identical(row$eurosl_usage_id, "S")
})

test_that("a synonym points at its accepted concept's UUID", {
  out <- eurosl_sample()
  syn <- out[out$canonical_name == "Achillea lanulosa", ]
  expect_identical(syn$taxonomic_status, "SYNONYM")
  expect_identical(syn$accepted_name_usage_id, "uuid-S")
  expect_identical(syn$genus, "Achillea")
  expect_identical(syn$family, "Compositae")
})

test_that("a misapplied synonym is dropped and a negated one is kept", {
  out <- eurosl_sample()
  expect_false("uuid-MIS" %in% out$taxon_id)
  kept <- out[out$taxon_id == "uuid-NON", ]
  expect_identical(kept$taxonomic_status, "SYNONYM")
  expect_identical(kept$accepted_name_usage_id, "uuid-LS")
  # An accepted concept in a misapplied sense stays its own concept.
  auc <- out[out$taxon_id == "uuid-AUC", ]
  expect_identical(auc$taxonomic_status, "ACCEPTED")
})

test_that("the hierarchy is walked from the parent links", {
  out <- eurosl_sample()
  sp <- out[out$canonical_name == "Achillea millefolium", ]
  expect_identical(sp$parent_name_usage_id, "uuid-AG")
  expect_identical(sp$family, "Compositae")
  expect_identical(sp$kingdom, "Plantae")
  lich <- out[out$canonical_name == "Verrucaria aethiobola", ]
  expect_identical(lich$kingdom, "Fungi")
  expect_identical(lich$genus, "Verrucaria")
  # The self-parented Lichens root has no parent link.
  expect_true(is.na(out$parent_name_usage_id[out$taxon_id == "uuid-LI"]))
})

test_that("an aggregate is ranked for the aggregate fold and splits as a species", {
  out <- eurosl_sample()
  agg <- out[out$taxon_id == "uuid-AG", ]
  expect_identical(agg$taxon_rank, "SPECIES AGGREGATE")
  expect_identical(agg$specific_epithet, "millefolium")
  expect_true(is.na(agg$infraspecific_epithet))
  pre <- precompute_backbone(out)
  expect_identical(pre$canonical_name[pre$taxon_id == "uuid-AG"],
                   "Achillea millefolium aggr.")
})

test_that("a doubtful accepted taxon is DOUBTFUL and stays its own concept", {
  out <- eurosl_sample()
  d <- out[out$canonical_name == "Achillea dubia", ]
  expect_identical(d$taxonomic_status, "DOUBTFUL")
  expect_true(d$doubtful)
  expect_true(is.na(d$accepted_name_usage_id))
})

test_that("eurosl_misapplied reads sensu and auct. against a preceding non", {
  expect_identical(
    eurosl_misapplied(c("Verrucaria laevata sensu", "Lecidea sapinea",
                        "Alectoria implexa auct.", "Lecidea enteroleuca"),
                      c("Koerb. non Ach.", "(Fr.) Zahlbr. non sensu Vain.",
                        NA, "Ach. non Nyl. nec auct.")),
    c(TRUE, FALSE, TRUE, FALSE))
})

test_that("a synonym below genus rank takes its genus from its own name", {
  out <- eurosl_sample()
  sec <- out[out$taxon_id == "uuid-SEC", ]
  expect_identical(sec$genus, "Ptarmica")
  expect_identical(sec$family, "Compositae")
  expect_true(is.na(sec$specific_epithet))
})
