# Moved out of tests/testthat/test-req-basic-d.R (attic).

test_that("SR0601 a figure code function writes its R script to the file given", {
  f <- withr::local_tempfile(fileext = ".R")
  code <- tfl_fig_km(file = f)
  expect_true(file.exists(f))
  expect_identical(readLines(f, warn = FALSE), as.character(unlist(strsplit(code, "\n", fixed = TRUE))))
})


test_that("SR0408 tflspec.data_expr and tflspec.fig_path set the code's data and where it saves", {
  withr::local_options(tflspec.data_expr = "adam_data${ds}", tflspec.fig_path = "file.path(\"figs\", \"{plot_id}.png\")")
  spec <- tfl_example_fig_spec()
  id <- spec$plots$plot_id[1L]
  code <- paste(tfl_fig_code(spec, id), collapse = "\n")
  expect_match(code, "adam_data$", fixed = TRUE)
  expect_match(code, sprintf("file.path(\"figs\", \"%s.png\")", id), fixed = TRUE)
})
