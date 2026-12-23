# A listing's column label written `A\nB` (a backslash and an n, as a YAML
# plain value has it) is a line break where the program is run and where the
# preview is run: tfl_content_run() gives the label the program has.

test_that("a listing's label with a written \\n is a line break in the run, as in the code", {
  skip_on_cran()
  skip_if_not_installed("rtfreporter")
  recs <- as.data.frame(utils::head(tflspec::adae, 5L))
  col <- function(label) list(fn = "listing_col", args = list(vars = "AEDECOD", label = label))
  o <- spec_output("listing", "L-1", content = list(
    tfl_item("plan_listing", list(cols = list(col("Preferred\\nTerm"))))))
  st <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  o <- tfl_resolve_output(o, st)
  code <- paste(tfl_content_code(o), collapse = "\n")
  expect_match(code, "label = \"Preferred\\nTerm\"", fixed = TRUE)
  p <- tfl_content_run(o, recs)
  # (the label as the plan holds it, whatever layer and argument carry it)
  txt <- unlist(rapply(p$layers, function(x) if (is.character(x)) x, how = "unlist"))
  expect_true("Preferred\nTerm" %in% txt)
  expect_false("Preferred\\nTerm" %in% txt)
})
