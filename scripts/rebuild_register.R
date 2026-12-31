# Rebuild the genus register and backend coverage over register_backbones().
#
# Every input is the build manifest/manifest.json serves, identified by its
# content id: a local copy (output/<name>/<name>.vtr, the taxify data
# directory, or an earlier download into output/register_inputs/) is used when
# it hashes to that id, and otherwise the content-addressed asset is
# downloaded into output/register_inputs/ and checked. The taxify data
# directory is only read, never refreshed, since other projects pin builds
# there. Build only: scripts/publish_register.R publishes the result.
#
# `<name>=<content_id>` pins a backbone to another build published under its
# current release tag, by the content id of its content-addressed asset, for a
# release whose current build is defective (colxr-2026.09's last cut had no
# classification, #63, and its first cut c454... was pinned until COL XR was
# rebuilt).
#
# Usage (from the repository root):
#   Rscript scripts/rebuild_register.R <version> [<name>=<content_id> ...]

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L) {
  stop("Usage: rebuild_register.R <version> [<name>=<content_id> ...]",
       call. = FALSE)
}
version <- args[[1L]]
pins <- args[-1L]
pins <- stats::setNames(sub("^[^=]+=", "", pins), sub("=.*$", "", pins))

repo <- normalizePath(".", winslash = "/")
suppressMessages(devtools::load_all(repo, quiet = TRUE))
manifest_path <- file.path(repo, "manifest", "manifest.json")
options(taxifydb.output_dir = file.path(repo, "output"))
manifest <- jsonlite::read_json(manifest_path)$backends
dd <- taxify::taxify_data_dir()
inputs <- file.path(repo, "output", "register_inputs")

md5 <- function(f) unname(tools::md5sum(f))

paths <- stats::setNames(character(0), character(0))
for (nm in register_backbones()) {
  entry <- manifest[[nm]]
  want <- entry$content_id
  url <- entry$content_url %||% entry$full_url
  if (nm %in% names(pins)) {
    want <- pins[[nm]]
    url <- sprintf("%s/%s-%s.vtr", dirname(entry$full_url), nm, want)
  }
  if (is.null(want)) stop(nm, ": the manifest records no content id", call. = FALSE)
  fetched <- file.path(inputs, nm, paste0(nm, ".vtr"))
  cand <- c(output     = file.path(repo, "output", nm, paste0(nm, ".vtr")),
            installed  = file.path(dd, nm, "latest", paste0(nm, ".vtr")),
            downloaded = fetched)
  cand <- cand[file.exists(cand)]
  hit <- names(cand)[vapply(cand, md5, character(1L)) == want]
  if (length(hit)) {
    src <- hit[[1L]]
    p <- cand[[src]]
  } else {
    dir.create(dirname(fetched), recursive = TRUE, showWarnings = FALSE)
    curl::curl_download(url, fetched, quiet = TRUE)
    if (!identical(md5(fetched), want)) {
      stop(sprintf("%s: %s does not hash to %s", nm, url, want), call. = FALSE)
    }
    src <- "downloaded"
    p <- fetched
  }
  cat(sprintf("  %-12s %-10s %s\n", nm, src, want))
  paths[nm] <- normalizePath(p, winslash = "/")
}

res <- build_register(backbone_paths = paths, version = version,
                      manifest_path = manifest_path, verbose = TRUE)
d <- vectra::collect(vectra::tbl(res$register))
cat("\nregister rows:", format(nrow(d), big.mark = ","),
    " without kingdom:", sum(is.na(d$kingdom)), "\n")
cv <- vectra::collect(vectra::tbl(res$coverage))
cat("coverage rows:", format(nrow(cv), big.mark = ","),
    " backbones:", length(unique(cv$backend)), "\n")
