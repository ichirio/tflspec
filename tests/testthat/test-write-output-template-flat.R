# A file has one form of `template:`: its arguments directly under it,
# beside `name:` -- whatever the template turns out to be, a figure design's
# preset too (#1085: a forest_hr report without its required arguments was
# written with `args:`, which its reader refuses)

test_that("a preset-named template is written flat and reads back (#1085)", {
  o <- tfl_output("F-1", "figure", template = list(name = "forest_hr",
                                                    args = list(subgroups = "SEX")))
  d <- tempfile("tpl-flat-")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  f <- file.path(d, "F-1.yml")
  tfl_write_output(o, f)
  txt <- readLines(f)
  expect_false(any(grepl("^\\s+args:", txt)))
  expect_true(any(grepl("^\\s+subgroups:", txt)))
  back <- tfl_read_output(f)
  expect_identical(back$template$name, "forest_hr")
  expect_identical(unlist(back$template$args$subgroups), "SEX")
})
