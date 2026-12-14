# The R template builders take the table look from the series'
# standard_table_style.yml (tflspec#1183 B1)

test_that("the builders' N line and count cell are standard_table_style.yml's", {
  lk <- tflspec:::.table_look()
  y <- yaml::read_yaml(system.file("series", "tflspec_v1", "templates", "standard_table_style.yml",
                                   package = "tflspec"))
  hdr <- Filter(function(cd) identical(cd$id, "header"), y$content)[[1L]]$plan_col_header$header
  expect_identical(lk$n, hdr[[4L]]$text)
  expect_identical(lk$count, "{n} ({p:.1f%})")
  x <- tfl_template_expand("km_table", list(by_levels = c("A", "B")))
  ch <- Filter(function(it) identical(it$fn, "plan_col_header"), x$content)[[1L]]
  expect_identical(ch$args$header[[4L]]$text, lk$n)
})
