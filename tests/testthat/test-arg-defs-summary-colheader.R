# t_summary's col_header is a table of the whole header, one row a cell
# (SR1399), so a screen draws a table field

test_that("t_summary's col_header defines its table columns", {
  d <- tfl_arg_defs(template = "tflspec_v1/t_summary")
  cols <- d$columns[[match("col_header", d$name)]]
  expect_identical(names(cols), c("line", "cols", "span", "text", "align", "bold",
                                  "border_top", "border_bottom"))
  expect_identical(cols$text$input, "text")
})
