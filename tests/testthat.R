library(testthat)
library(tflspec)
# On CRAN (NOT_CRAN is not "true") only the files named in
# tests/testthat/cran-files.txt run: a short set that shows the package works on
# that machine (the whole way once for a table, a listing and a figure, and
# every main exported function called).  A new test file is not in the list, so
# it runs in our own CI (NOT_CRAN=true: every file) until it is added.
filter <- NULL
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  f <- readLines(file.path("testthat", "cran-files.txt"))
  f <- f[nzchar(f) & !startsWith(f, "#")]
  filter <- paste0("^(", paste(gsub(".", "[.]", sub("^test-(.*)[.]R$", "\\1", f), fixed = TRUE), collapse = "|"), ")$")
}
test_check("tflspec", filter = filter)
