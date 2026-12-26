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

source("tools/cran-common.R")
files <- c(file.path("tests/testthat", listed), list.files("tests/testthat", "^helper-.*[.]R$", full.names = TRUE))
txt <- paste(vapply(files, cran_text, ""), collapse = "\n")
called <- vapply(main, function(f) grepl(paste0("(^|[^A-Za-z0-9._])", gsub(".", "[.]", f, fixed = TRUE), "[ ]*\\("), txt), NA)
cat("exported:", length(ex), " dotted (left out):", length(dotted), " for the app (left out):",
    length(intersect(ex, app)) - length(intersect(dotted, app)), " main:", length(main),
    " called in the set:", sum(called), "\n")
if (any(!called)) cat("not called:", paste(main[!called], collapse = " "), "\n")
if ("--check" %in% commandArgs(TRUE) && any(!called)) quit(status = 1)
