# SR1549: what is read of a data file is kept while the file is the same, so an app that draws
# a preview again at every edit reads once.

test_that("SR1549 a data file is read once while it is the same, and again when it changed or another thing is asked", {
  f <- withr::local_tempfile()
  writeLines("a", f)
  n <- 0L
  read <- function(path) {
    n <<- n + 1L
    readLines(path)
  }
  kept <- function(key = "k") tflspec:::.data_file_kept(f, key, read)
  expect_identical(kept(), "a")
  expect_identical(kept(), "a")
  expect_identical(n, 1L)
  writeLines(c("a", "b"), f)
  expect_identical(kept(), c("a", "b"))
  expect_identical(n, 2L)
  kept("other")
  expect_identical(n, 3L)
})

test_that("SR1549 a read that stops keeps nothing, and only so many are held", {
  f <- withr::local_tempfile()
  writeLines("a", f)
  expect_error(tflspec:::.data_file_kept(f, "stops", function(path) stop("no")), "no")
  expect_identical(tflspec:::.data_file_kept(f, "stops", function(path) "yes"), "yes")
  max <- tflspec:::.data_file_kept_max
  n <- 0L
  read <- function(path) {
    n <<- n + 1L
    n
  }
  for (i in seq_len(max + 1L)) tflspec:::.data_file_kept(f, paste0("many", i), read)
  expect_length(tflspec:::.data_file_cache$kept, max)
  tflspec:::.data_file_kept(f, paste0("many", max + 1L), read)
  expect_identical(n, max + 1L)
  tflspec:::.data_file_kept(f, "many1", read)
  expect_identical(n, max + 2L)
})
