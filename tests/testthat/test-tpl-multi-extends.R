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
