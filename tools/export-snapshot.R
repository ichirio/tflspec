# Writes the interface snapshot test-export-snapshot.R compares with:
# tests/testthat/fixtures/export-snapshot/{user,dot,schema}.csv.
# Run from the package folder after a deliberate change of the exports,
# their formals or tfl_schema()'s shape, and commit the tables with it:
#   Rscript tools/export-snapshot.R
pkgload::load_all(".", quiet = TRUE, helpers = FALSE)
sys.source(file.path("tests", "testthat", "helper-export-snapshot.R"), envir = environment())
for (f in es_write(".")) message("wrote ", f)
