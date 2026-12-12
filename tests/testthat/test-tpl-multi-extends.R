# Several `extends:` (canon 12-07): tflspec_summary extends two parents,
# standard_letter (the page, its paper written out) and
# standard_table_style (the table's cards).  The chain is the parents in
# the order written, then the definition; its style is the look.

test_that("tflspec_summary's chain: its two parents, then itself", {
  d <- tflspec:::.tpl_def("tflspec_v1/tflspec_summary")
  expect_identical(attr(d, "chain"), c("standard_letter", "standard_table_style", "tflspec_summary"))
  expect_identical(attr(d, "style"), "standard_letter+standard_table_style")
  # (the page standard_letter's, written out; the cards standard_table_style's)
  expect_identical(d$page$rtf_page$paper_size, "letter")
  expect_identical(d$page$rtf_style$font_size_half_points, 18L)
})
