# .data_file_kept(): what is read from a dataset file is read once while the
# file is as it was.

test_that(".data_file_kept(): read once per path and key while the file is as it was; an error is not kept", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("a", "1"), f)
  reads <- 0L
  read <- function(path) {
    reads <<- reads + 1L
    readLines(path)
  }
  expect_identical(.data_file_kept(f, "lines", read), c("a", "1"))
  expect_identical(.data_file_kept(f, "lines", read), c("a", "1"))
  expect_identical(reads, 1L)
  # another thing read of the same file is another value
  expect_identical(.data_file_kept(f, "count", function(p) length(read(p))), 2L)
  expect_identical(reads, 2L)
  # the file written again: read again
  writeLines(c("a", "1", "2"), f)
  expect_identical(.data_file_kept(f, "lines", read), c("a", "1", "2"))
  expect_identical(reads, 3L)
  # an error is raised and not kept
  expect_error(.data_file_kept(f, "bad", function(p) stop("no")), "no")
  expect_identical(.data_file_kept(f, "bad", function(p) "yes"), "yes")
  # the file gone: read again, nothing of the kept value
  unlink(f)
  expect_error(suppressWarnings(.data_file_kept(f, "lines", read)))
  expect_identical(reads, 4L)
})

test_that(".data_file_kept(): past its bound the memo is dropped", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines("a", f)
  testthat::local_mocked_bindings(.data_file_memo_max = 2L, .package = "tflspec")
  for (k in c("one", "two", "three")) .data_file_kept(f, k, function(p) k)
  expect_lte(length(.data_file_memo), 2L)
  expect_identical(.data_file_kept(f, "three", function(p) "read again"), "three")
})
