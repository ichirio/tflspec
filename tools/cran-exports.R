# Which exported functions the CRAN set (tests/testthat/cran-files.txt) calls
# directly.  Main = the exported functions of NAMESPACE, less the dotted ones
# (internal helpers, exported for the app) and the ones the help page
# tflspec-for-tflplanner names (the app's).  A function counts as called when
# `name(` stands in a listed test file's code that runs on CRAN (a test_that()
# block with skip_on_cran(), or with a helper of the file that calls it, does
# not run there) or in a helper file.
# Run from the package folder:  Rscript tools/cran-exports.R [--check] [--show-skipped]
ns <- readLines("NAMESPACE")
ex <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", ns, value = TRUE))
dotted <- grep("^[.]", ex, value = TRUE)
app <- sub("^\\\\alias\\{(.*)\\}$", "\\1", grep("^\\\\alias\\{", readLines("man/tflspec-for-tflplanner.Rd"), value = TRUE))
main <- setdiff(ex, c(dotted, app))
listed <- readLines("tests/testthat/cran-files.txt")
listed <- listed[nzchar(listed) & !startsWith(listed, "#")]

# the text of a file that runs on CRAN
cran_text <- function(file) {
  exprs <- parse(file, keep.source = TRUE)
  src <- vapply(attr(exprs, "srcref"), function(s) paste(as.character(s), collapse = "\n"), "")
  # helpers of the file that skip on CRAN (ep_skip <- function() { skip_on_cran() ... })
  skipper <- character()
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    if (is.call(e) && identical(e[[1L]], as.name("<-")) && is.name(e[[2L]]) &&
        grepl("skip_on_cran", src[i], fixed = TRUE)) skipper <- c(skipper, as.character(e[[2L]]))
  }
  is_test <- vapply(exprs, function(e) is.call(e) && identical(e[[1L]], as.name("test_that")), NA)
  skips <- vapply(src, function(s) grepl("skip_on_cran", s, fixed = TRUE) ||
                    any(vapply(skipper, function(k) grepl(paste0("\\b", k, "\\("), s), NA)), NA)
  # a file whose own top-level code skips (skip_on_cran() outside a test) runs nothing
  if (any(!is_test & skips & !vapply(exprs, function(e) is.call(e) && identical(e[[1L]], as.name("<-")), NA))) return("")
  paste(src[!(is_test & skips)], collapse = "\n")
}
files <- c(file.path("tests/testthat", listed), list.files("tests/testthat", "^helper-.*[.]R$", full.names = TRUE))
txt <- paste(vapply(files, cran_text, ""), collapse = "\n")
called <- vapply(main, function(f) grepl(paste0("(^|[^A-Za-z0-9._])", gsub(".", "[.]", f, fixed = TRUE), "[ ]*\\("), txt), NA)
cat("exported:", length(ex), " dotted (left out):", length(dotted), " for the app (left out):",
    length(intersect(ex, app)) - length(intersect(dotted, app)), " main:", length(main),
    " called in the set:", sum(called), "\n")
if (any(!called)) cat("not called:", paste(main[!called], collapse = " "), "\n")
if ("--check" %in% commandArgs(TRUE) && any(!called)) quit(status = 1)
