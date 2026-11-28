# Publish the genus register and backend coverage that
# scripts/rebuild_register.R built, and record both in the build-side manifest
# and in taxify's runtime manifest.
#
# Usage (from the repository root):
#   Rscript scripts/publish_register.R <version> <taxify manifest_v3.json>

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L) {
  stop("Usage: publish_register.R <version> <taxify manifest_v3.json>",
       call. = FALSE)
}
version     <- args[[1L]]
rt_manifest <- args[[2L]]

repo <- normalizePath(".", winslash = "/")
suppressMessages(devtools::load_all(repo, quiet = TRUE))
db_manifest <- file.path(repo, "manifest", "manifest.json")

notes <- sprintf(paste0(
  "Genus register and backend coverage over the %d backbones of ",
  "register_backbones(), rebuilt %s against their published builds."),
  length(register_backbones()), format(Sys.Date()))

for (nm in c("genus_register", "backend_coverage")) {
  out  <- file.path(repo, "output", nm)
  vtr  <- file.path(out, paste0(nm, ".vtr"))
  meta <- file.path(out, paste0(nm, ".meta"))
  message("=== ", nm, " ===")
  publish_release(nm, version, vtr,
                  meta_path = if (file.exists(meta)) meta else NULL,
                  notes = notes)
  for (m in c(db_manifest, rt_manifest)) update_manifest(m, nm, version, vtr)
}
cat("published and recorded: genus_register, backend_coverage", version, "\n")
