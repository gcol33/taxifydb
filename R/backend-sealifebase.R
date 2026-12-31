# SeaLifeBase backbone: thin wrapper over the shared rfishbase reader in
# backend-fishbase.R (server = "sealifebase"). SeaLifeBase carries Kingdom and
# Phylum columns of its own, so no defaults are needed.

.sealifebase_url <- "https://sealifebase.ropensci.org"


#' @rdname build_backend
#' @export
build_sealifebase <- function(output_dir = NULL, version = NULL,
                              verbose = TRUE) {
  output_dir <- output_dir %||% .output_dir("sealifebase")
  rel <- rfishbase_release("sealifebase")
  if (is.null(version)) version <- rel$version

  df <- .read_rfishbase_backbone("sealifebase", rel$release, verbose = verbose)
  df <- normalize_backbone(df, .rfishbase_col_map, .rfishbase_extra_cols)

  if (verbose) message("Precomputing keys and embedding synonyms...")
  df <- precompute_backbone(df)

  vtr_path <- file.path(output_dir, "sealifebase.vtr")
  build_vtr(df, vtr_path, "sealifebase", version, .sealifebase_url, rel$date)
  invisible(vtr_path)
}
