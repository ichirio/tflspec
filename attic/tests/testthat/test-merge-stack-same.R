# Moved out of tests/testthat/test-merge-stack-same.R (attic).

test_that("a template with a part (pk_conc) and a report that writes the same part: one part", {
  st <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  o <- tfl_set_report_set(tfl_output("X-PK", "table", label = "pk",
                  template = list(name = "pk_conc", population = "SAF")), "SAF")
  parts <- function(r) Filter(function(i) identical(i$fn, "plan_append"), r$content)
  expect_length(parts(tfl_resolve_output(o, st)), 1L)
  # the report's own card for the part, as tflplanner writes it (other arguments)
  o$content <- list(tfl_item("plan_append", list(name = "summary", data = list(source = "ard"))))
  p <- parts(tfl_resolve_output(o, st))
  expect_length(p, 1L)
  expect_identical(p[[1L]]$args$name, "summary")
  expect_false(is.null(p[[1L]]$args$content))
})
