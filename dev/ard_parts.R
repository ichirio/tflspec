# Writes the package's sample standard's ARD part files
# (inst/extdata/standard/ard_methods.yml, ard_statistics.yml) from the
# built-in catalogs (R/ard_catalog.R): the one source is the R built-in, and
# tests/testthat/test-ard-parts.R checks the files equal it.  Run from the
# package folder after changing the built-in:
#   Rscript dev/ard_parts.R
pkgload::load_all(".", quiet = TRUE)
d <- file.path("inst", "extdata", "standard")
tfl_write_ard_methods(.ard_methods_builtin(), file.path(d, "ard_methods.yml"))
tfl_write_ard_statistics(.ard_statistics_builtin(), file.path(d, "ard_statistics.yml"))
