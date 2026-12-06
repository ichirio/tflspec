# Writes the package's sample standard's part files
# (inst/extdata/standard/ard_methods.yml, ard_statistics.yml,
# code_templates.yml, setup_code.yml) from the built-in (R/ard_catalog.R,
# tfl_builtin_standards()): the one source is the R built-in, and
# tests/testthat/test-ard-parts.R and test-code-parts.R check the files
# equal it.  Run from the package folder after changing the built-in:
#   Rscript dev/standard_parts.R
pkgload::load_all(".", quiet = TRUE)
d <- file.path("inst", "extdata", "standard")
tfl_write_ard_methods(.ard_methods_builtin(), file.path(d, "ard_methods.yml"))
tfl_write_ard_statistics(.ard_statistics_builtin(), file.path(d, "ard_statistics.yml"))
b <- tfl_builtin_standards()
tfl_write_code_templates(b$code_templates, file.path(d, "code_templates.yml"))
tfl_write_setup_code(b$setup_code, file.path(d, "setup_code.yml"))
