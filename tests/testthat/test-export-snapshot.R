# The interface pinned (helper-export-snapshot.R): a change of the user
# exports, the dot exports another package calls, or tfl_schema()'s shape
# fails here until tools/export-snapshot.R writes the tables again and they
# are committed with the change.

es_check <- function(k) {
  f <- file.path(test_path("fixtures", "export-snapshot"), paste0(k, ".csv"))
  if (!file.exists(f)) skip(paste0("no ", k, ".csv yet: run tools/export-snapshot.R"))
  now <- es_tables(k)[[k]]
  d <- es_diff(now, es_read(f))
  expect(!length(d), paste0(k, ".csv differs (run tools/export-snapshot.R if meant): ",
                            paste(d, collapse = "; ")))
}

test_that("the user exports and their formals are the snapshot's", {
  es_check("user")
})

test_that("the dot exports and their formals are the snapshot's", {
  es_check("dot")
})

test_that("tfl_schema()'s shape is the snapshot's", {
  skip_on_cran()
  es_check("schema")
})
