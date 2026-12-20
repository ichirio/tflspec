# Moved out of tests/testthat/test-req-basic-d.R (attic).

test_that("SR0601 a figure code function writes its R script to the file given", {
  f <- withr::local_tempfile(fileext = ".R")
  code <- tfl_fig_km(file = f)
  expect_true(file.exists(f))
  expect_identical(readLines(f, warn = FALSE), as.character(unlist(strsplit(code, "\n", fixed = TRUE))))
})

