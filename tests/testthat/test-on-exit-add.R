# A test that opens a helper (local_*(), withr_tempdir()) and then calls
# on.exit() with no `add = TRUE` throws the helper's clean-up away: the
# folder or setting it made stays for the files that run later.

test_that("no test block calls on.exit() without add = TRUE after a helper that cleans up", {
  dir <- testthat::test_path()
  skip_if_not(dir.exists(dir) && length(list.files(dir, "^test-.*[.]R$")) > 20L)
  helper <- "local_[A-Za-z_]+\\(|withr_tempdir\\(|defer\\("
  bad <- character()
  for (f in list.files(dir, "^test-.*[.]R$", full.names = TRUE)) {
    x <- readLines(f, warn = FALSE)
    start <- grep("^test_that\\(", x)
    if (!length(start)) next
    stop_at <- c(start[-1L] - 1L, length(x))
    for (k in seq_along(start)) {
      blk <- x[start[k]:stop_at[k]]
      first <- grep(helper, blk)
      if (!length(first)) next
      hit <- grep("\\bon\\.exit\\(", blk)
      # (an on.exit() before the first helper is replaced by nothing)
      hit <- hit[hit > min(first)]
      # (a call that goes on to the next lines holds its `add` there)
      for (h in hit) {
        if (!grepl("add\\s*=\\s*TRUE", paste(blk[h:min(h + 3L, length(blk))], collapse = " "))) {
          bad <- c(bad, sprintf("%s:%d", basename(f), start[k] + h - 1L))
        }
      }
    }
  }
  expect_identical(bad, character(), info = paste("on.exit() without add = TRUE after a helper:", paste(bad, collapse = ", ")))
})
