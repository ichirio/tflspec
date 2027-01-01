# A param's one-line definition (a YAML flow map) with a comma in an unquoted text is cut at the comma:
# the rest becomes a key such as `stacked in the cell.`.  No param or param column of the series has one.
test_that("no param or column of the series' templates has a key cut from a text", {
  files <- list.files(system.file("series", package = "tflspec"), "\\.yml$", recursive = TRUE, full.names = TRUE)
  files <- files[grepl("/templates/", files)]
  expect_gt(length(files), 20L)
  odd <- function(x) { n <- names(x); n[grepl("[ ,.]", n)] }
  found <- character()
  for (f in files) {
    pr <- yaml::read_yaml(f)$params
    for (p in names(pr)) {
      if (!is.list(pr[[p]])) next
      o <- odd(pr[[p]]); if (length(o)) found <- c(found, paste(basename(f), p, o))
      for (cn in names(pr[[p]]$columns)) {
        o <- if (is.list(pr[[p]]$columns[[cn]])) odd(pr[[p]]$columns[[cn]]) else character()
        if (length(o)) found <- c(found, paste(basename(f), p, cn, o))
      }
    }
  }
  expect_identical(found, character())
})
