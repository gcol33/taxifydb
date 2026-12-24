# Sources that split the name over a genus and an epithet column. A record that
# lacks one of the two names no species.

test_that(".binomial names a species only when both parts are there", {
  expect_equal(
    .binomial(c("Rana", NA, "Rana", "", "NA", "Rana"),
              c("temporaria", "bufo", NA, "bufo", "bufo", " ")),
    c("Rana temporaria", NA, NA, NA, NA, NA)
  )
})

test_that(".binomial opens up underscores and capitalises the genus", {
  expect_equal(.binomial("chaenopsis", "alepidota_alepidota"),
               "Chaenopsis alepidota alepidota")
  expect_equal(.binomial("x Festulolium", "loliaceum"),
               "x Festulolium loliaceum")
})

test_that("parse_globtherm drops records without a genus or an epithet", {
  df <- as.data.frame(matrix("", nrow = 4L, ncol = 43L))
  names(df) <- paste0("v", 1:43)
  names(df)[c(1, 2, 4, 5, 23, 24, 43)] <-
    c("Genus", "Species", "Tmax", "max_metric", "tmin", "min_metric", "Class")
  df$Genus   <- c("Rana", "GM-10-261", NA, NA)
  df$Species <- c("temporaria", NA, "bufo", NA)
  df$Tmax    <- c("35", "40", "41", "42")
  df$max_metric <- "ctmax"
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  utils::write.csv(df, f, row.names = FALSE)

  out <- parse_globtherm(f)
  expect_equal(out$canonical_name, "Rana temporaria")
  expect_equal(out$thermal_max_c, 35)
})

test_that("parse_tree_of_sex drops records without an epithet", {
  dir <- tempfile("tos")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::write.csv(
    data.frame(Genus = c("Silene", "Silene"), species = c("latifolia", NA),
               `Sexual system` = c("dioecy", "gynodioecy"),
               check.names = FALSE),
    file.path(dir, "plants.csv"), row.names = FALSE)
  out <- parse_tree_of_sex(dir)
  expect_equal(out$canonical_name, "Silene latifolia")
})
