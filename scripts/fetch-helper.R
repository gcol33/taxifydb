# Download helper for the enrichments whose hosts serve files to browsers only
# (hosts, clopla, chowdhury). Sourcing this file sets the option
# `taxifydb.fetch_helper`, which the package calls for those sources. The work is
# done by scripts/py/cf_fetch.py, run by a Python with curl_cffi installed.
#
# Usage (from the repository root):
#   source("scripts/fetch-helper.R")

.cf_fetch_script <- function() {
  p <- file.path(.fetch_helper_dir, "py", "cf_fetch.py")
  if (!file.exists(p)) stop("Not found: ", p, call. = FALSE)
  p
}


#' pyenv-managed interpreters, newest version first
#'
#' PATH-based discovery cannot see these under Rscript, where Rtools' own
#' `usr/bin/python` shadows the user's python on PATH. Scans the pyenv versions
#' tree directly (Windows `pyenv-win` layout and the unix layout), honouring
#' `PYENV_ROOT`.
#' @return Character vector of python executable paths (may be empty).
#' @noRd
.pyenv_pythons <- function() {
  win  <- .Platform$OS.type == "windows"
  root <- Sys.getenv("PYENV_ROOT", unset = "")
  if (!nzchar(root)) {
    root <- if (win) file.path(path.expand("~"), ".pyenv", "pyenv-win")
            else     file.path(path.expand("~"), ".pyenv")
  }
  glob <- if (win) file.path(root, "versions", "*", "python.exe")
          else     file.path(root, "versions", "*", "bin", "python")
  pv <- Sys.glob(glob)
  if (!length(pv)) return(character(0))
  # Order by the version directory name, newest first.
  vdir  <- if (win) dirname(pv) else dirname(dirname(pv))
  ord   <- tryCatch(order(numeric_version(basename(vdir), strict = FALSE),
                          decreasing = TRUE),
                    error = function(e) seq_along(pv))
  pv[ord]
}

#' Paths registered with the Windows Python launcher (`py -0p`)
#' @return Character vector of python executable paths (may be empty).
#' @noRd
.py_launcher_pythons <- function() {
  if (.Platform$OS.type != "windows") return(character(0))
  launcher <- Sys.which("py")
  if (!nzchar(launcher)) return(character(0))
  out <- tryCatch(system2(launcher, "-0p", stdout = TRUE, stderr = FALSE),
                  error = function(e) character(0))
  m <- regmatches(out, regexpr("[A-Za-z]:\\\\.*python\\.exe", out))
  m[nzchar(m)]
}

#' Locate a Python interpreter that can import curl_cffi
#'
#' Discovery is not limited to PATH, because under Rscript Rtools' bundled
#' `usr/bin/python` (no curl_cffi) shadows the user's interpreter. Candidates,
#' in order: `TAXIFYDB_PYTHON`, `RETICULATE_PYTHON`, pyenv-managed versions
#' (newest first), interpreters registered with the Windows `py` launcher, then
#' `python3` / `python` on PATH. The first candidate that can import `curl_cffi`
#' wins. Errors (listing what was tried) if none qualifies.
#' @return Path to a usable python executable.
#' @noRd
.cf_python <- function() {
  cands <- c(Sys.getenv("TAXIFYDB_PYTHON", ""),
             Sys.getenv("RETICULATE_PYTHON", ""),
             .pyenv_pythons(),
             .py_launcher_pythons(),
             Sys.which("python3"), Sys.which("python"))
  cands <- unique(unname(cands[nzchar(cands)]))
  has <- function(py, mods) {
    tryCatch(
      system2(py, c("-c", shQuote(paste0("import ", paste(mods, collapse = ", ")))),
              stdout = FALSE, stderr = FALSE) == 0L,
      error = function(e) FALSE)
  }
  # curl_cffi clears most walls, but a host running a JavaScript challenge
  # needs nodriver too, so an interpreter carrying both is preferred over the
  # first one that merely imports curl_cffi -- otherwise the browser rung is
  # unavailable on a machine where the two live in different interpreters.
  with_curl <- Filter(function(py) has(py, "curl_cffi"), cands)
  if (!length(with_curl)) {
    stop("No Python with curl_cffi found. Cloudflare-gated enrichments ",
         "(hosts, usda_fungus_host, clopla) need it at build time.\n",
         "Tried:\n  ", paste(cands, collapse = "\n  "), "\n",
         "Install with:\n  pip install curl_cffi nodriver\n",
         "or point TAXIFYDB_PYTHON at a suitable interpreter.", call. = FALSE)
  }
  both <- Filter(function(py) has(py, c("curl_cffi", "nodriver")), with_curl)
  if (length(both)) both[[1L]] else with_curl[[1L]]
}


.fetch_helper_dir <- local({
  frames <- Filter(Negate(is.null), lapply(sys.frames(), function(e) e$ofile))
  here <- if (length(frames)) dirname(frames[[length(frames)]]) else "scripts"
  normalizePath(here, winslash = "/")
})


options(taxifydb.fetch_helper = function(mode, args, dest) {
  status <- system2(.cf_python(),
                    c(shQuote(.cf_fetch_script()), mode,
                      shQuote(c(args, dest))))
  if (status != 0L) {
    stop(sprintf("cf_fetch.py %s failed: %s", mode, args[[1L]]), call. = FALSE)
  }
})
