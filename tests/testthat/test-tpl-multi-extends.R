# Several `extends:` (canon 12-07): t_summary extends two parents,
# page_standard (the page, its paper written out) and
# style_table (the table's cards).  The chain is the parents in
# the order written, then the definition; its style is the look.

test_that("t_summary's chain: its two parents, then itself", {
  d <- tflspec:::.tpl_def("tflspec_v1/t_summary")
  expect_identical(attr(d, "chain"), c("page_standard", "style_table", "t_summary"))
  expect_identical(attr(d, "style"), "page_standard+style_table")
  # (the page page_standard's, written out; the cards style_table's)
  expect_identical(d$page$rtf_page$paper_size, "letter")
  expect_identical(d$page$rtf_style$font_size_half_points, 18L)
})

test_that("SR0213 tfl_template_resolve() lays the template out as the report's cards, in order", {
  r <- tfl_template_resolve(list(id = "R-1", kind = "table", label = "x",
                                 template = list(name = "tflspec_v1/t_summary", population = "SAF",
                                                 by = "TRT01A", continuous = "AGE")),
                            study = list(settings = list()))
  fns <- vapply(r$content, function(it) it$fn, "")
  expect_true(all(c("table_plan") %in% fns))
  expect_gt(length(fns), 1L)
  expect_true(all(vapply(r$content, function(it) is.character(it$fn) && is.list(it$args), NA)))
  # the template's analyses came with it
  expect_gt(length(r$ard$analyses), 0L)
})
