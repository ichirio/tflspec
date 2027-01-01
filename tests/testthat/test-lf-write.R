# The files the package writes end every line with "\n" on every system
# (writeLines() to a path ends each line "\r\n" on Windows)

has_cr <- function(f) any(readBin(f, "raw", file.size(f)) == as.raw(13L))

test_that("the central writers write \\n line ends, UTF-8", {
  d <- withr::local_tempdir()
  f <- file.path(d, "a.txt")
  .write_utf8_lf(c("a: 1", "b: é"), f)
  expect_identical(readBin(f, "raw", file.size(f)),
                   c(charToRaw("a: 1\nb: "), as.raw(c(0xc3, 0xa9, 0x0a))))
  # the lines may be read from the file written
  .write_utf8_lf(c(.read_utf8(f), "more"), f)
  expect_identical(.read_utf8(f), c("a: 1", "b: \u00e9", "more"))
  y <- file.path(d, "a.yml")
  .yaml_write(list(a = 1, b = list("日", "x")), y)
  expect_false(has_cr(y))
  expect_identical(.yaml_read(y)$b[[1L]], "日")
  g <- file.path(d, "a.csv")
  .csv_write(data.frame(x = 1:2, y = c("a", "日")), g)
  expect_false(has_cr(g))
  expect_identical(.csv_read(g)$y, c("a", "日"))
})

test_that("a spec written by the package has no CR", {
  d <- withr::local_tempdir()
  f <- file.path(d, "study.yml")
  .write_utf8_lf(c("study_id: X", "keys: {id: USUBJID}"), f)
  expect_false(has_cr(f))
  # an existing file with CRLF is read as its lines and written again with LF
  writeBin(charToRaw("a: 1\r\nb: 2\r\n"), f)
  expect_identical(.read_utf8(f), c("a: 1", "b: 2"))
  .write_utf8_lf(.read_utf8(f), f)
  expect_identical(rawToChar(readBin(f, "raw", file.size(f))), "a: 1\nb: 2\n")
})
