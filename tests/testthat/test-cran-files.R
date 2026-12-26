# The list of the test files that run on CRAN (cran-files.txt, read by
# tests/testthat.R): every name is a test file there is, once; a rename or a
# delete that leaves a name behind would shrink the set without a word.

test_that("every file of the CRAN set exists, once", {
  f <- readLines(test_path("cran-files.txt"))
  f <- f[nzchar(f) & !startsWith(f, "#")]
  expect_gt(length(f), 50L)
  expect_false(anyDuplicated(f) > 0L)
  expect_true(all(grepl("^test-.*[.]R$", f)))
  expect_identical(f[!file.exists(test_path(f))], character())
})
