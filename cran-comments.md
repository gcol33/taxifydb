## New submission

taxifydb is the companion of taxify, which is on CRAN. taxify matches species
names against prepared data files; taxifydb builds those files from the original
databases. taxify calls it conditionally, when a user asks for a build from
source.

What is downloaded and written:

* Nothing is downloaded when the package is loaded, checked or its examples are
  run. A download happens only in a `build_*()` call.
* Builds are written to the directory the user names, and otherwise to a folder
  in the session's temporary directory.
* `build_all_name_lookups()` writes beside the data files that the user has
  installed with taxify, in taxify's `tools::R_user_dir()` directory. It runs
  only when called.

`\dontrun{}` is used for calls that download a complete source database (up to
several GB) and for the two functions that upload to a GitHub release and need
write access to the repository. The listing functions, a build of region
polygons from a local file and a manifest update are run.

## Test environments

* Local: Windows 11, R-devel (2026-11-17 r90926 ucrt), R CMD check --as-cran
* Local: Windows 11, R 4.6.1, test suite against taxify 0.7.1 and 0.9.2
* win-builder: R-devel (2026-12-27 r91164) and R-release 4.6.2, 1 NOTE each,
  check time 112 s and 113 s
* The test suite of taxify 0.7.1 (the CRAN version) passes with this package
  installed, without downloading data

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission. The words listed as possibly misspelled (GBIF, ITIS,
  PlantBase, WoRMS) are names of databases.
