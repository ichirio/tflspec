# SR1567: a report's own arrangement (`- wrap_plots: {heights: ...}`) changes
# its template's, argument by argument.

test_that("SR1567: a report's wrap_plots changes the arguments it names of its template's, in place", {
  d <- withr::local_tempdir()
  tplfig_study(d, c("adsl", "adlb"))
  st <- tfl_read_study_spec(d)
  arranged <- function(content) {
    f <- withr::local_tempfile(fileext = ".yml")
    writeLines(c("id: F-1", "kind: figure", "template:", "  name: tflspec_v1/f_box", "  population: SAF", "  from: ADLB",
                 "  param: ALT", "  by: TRT01A", "  value: AVAL", "content:", content), f)
    r <- tfl_resolve_output(tfl_read_output(f), st)
    list(fns = vapply(r$content, function(i) i$fn, ""), args = Filter(function(i) identical(i$fn, "wrap_plots"), r$content))
  }
  none <- arranged("  []")
  own <- arranged("  - wrap_plots: {plots: [n_plot, box], heights: [1, 4], guides: collect}")
  expect_identical(own$fns, none$fns)
  expect_length(own$args, 1L)
  a <- own$args[[1L]]$args
  expect_identical(unlist(a$plots), c("n_plot", "box"))
  expect_equal(unlist(a$heights), c(1, 4))
  expect_identical(a$guides, "collect")
  # what it does not name is the template's
  expect_identical(a$ncol, none$args[[1L]]$args$ncol)
})
