# Rscript tools/cran-verify.R <tarball> <package folder>
# The CRAN set (tests/testthat/cran-files.txt) run from the tarball's own tests
# and from the whole package's (built from the folder, nothing left out), both against the tarball installed: the run
# from the tarball has no failure, no error, and the same blocks run and skip
# (a block that runs fewer expectations) as the run from the whole package; a test that skips because a fixture
# is not in the tarball is a difference, so a failure of this script.
a <- commandArgs(TRUE)
tarball <- normalizePath(a[1L]); root <- normalizePath(a[2L])
lib <- tempfile("verify-lib-"); dir.create(lib)
unp <- tempfile("verify-src-"); dir.create(unp)
utils::untar(tarball, exdir = unp)
pkg <- file.path(unp, "tflspec")
status <- system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(lib), shQuote(pkg)),
                  stdout = FALSE, stderr = FALSE)
stopifnot(identical(status, 0L))
.libPaths(c(lib, .libPaths()))
Sys.unsetenv("NOT_CRAN")
library(testthat)
f <- readLines(file.path(root, "tests/testthat/cran-files.txt"))
f <- f[nzchar(f) & !startsWith(f, "#")]
filter <- paste0("^(", paste(gsub(".", "[.]", sub("^test-(.*)[.]R$", "\\1", f), fixed = TRUE), collapse = "|"), ")$")
run <- function(dir) {
  r <- withr::with_dir(dir, test_dir(".", filter = filter, package = "tflspec", load_package = "installed",
                                     reporter = "silent", stop_on_failure = FALSE, stop_on_warning = FALSE))
  rows <- do.call(rbind, lapply(r, function(t) {
    ex <- t$results
    sk <- vapply(ex, function(e) inherits(e, "expectation_skip"), NA)
    data.frame(file = t$file, test = t$test,
               ran = sum(!sk), skipped = any(sk),
               failed = sum(vapply(ex, function(e) inherits(e, c("expectation_failure", "expectation_error")), NA)),
               reason = paste(unique(vapply(ex[sk], conditionMessage, "")), collapse = " | "),
               stringsAsFactors = FALSE)
  }))
  rows[order(rows$file, rows$test), ]
}
cat("from the tarball's tests ...\n"); t0 <- Sys.time()
x <- run(file.path(pkg, "tests", "testthat"))
cat(sprintf("  %d test blocks, %d failed, %.0f s\n", nrow(x), sum(x$failed > 0), as.numeric(Sys.time() - t0, units = "secs")))
cat("from the whole package's tests (R CMD build of the folder, nothing left out) ...\n")
ref <- tempfile("verify-ref-"); dir.create(ref)
old <- setwd(ref)
status <- system2(file.path(R.home("bin"), "R"), c("CMD", "build", "--no-manual", shQuote(root)), stdout = FALSE, stderr = FALSE)
setwd(old)
stopifnot(identical(status, 0L))
utils::untar(list.files(ref, "[.]tar[.]gz$", full.names = TRUE), exdir = ref)
y <- run(file.path(ref, "tflspec", "tests", "testthat"))
cat(sprintf("  %d test blocks, %d failed\n", nrow(y), sum(y$failed > 0)))
# (the same blocks, each run or skipped as in the folder; why it skips may differ, as the
# data-raw/ of a block that skips on CRAN anyway is in the folder only)
key <- function(d) paste(d$file, d$test, d$ran, d$skipped, sep = " | ")
only_x <- setdiff(key(x), key(y)); only_y <- setdiff(key(y), key(x))
if (length(only_x) || length(only_y)) {
  cat("DIFFERENT (blocks or skips):\n")
  cat(utils::head(c(paste("left-out build only:", only_x), paste("whole only:", only_y)), 40), sep = "\n")
}
cat(sprintf("blocks of the CRAN set: %d; %d run expectations, %d skip altogether, %d run in part\n",
            nrow(x), sum(x$ran > 0L & !x$skipped), sum(x$ran == 0L), sum(x$ran > 0L & x$skipped)))
ok <- sum(x$failed > 0) == 0L && !length(only_x) && !length(only_y)
cat(if (ok) "VERIFIED: the CRAN set is green from the tarball, same skips as from the whole package\n" else "NOT VERIFIED\n")
quit(status = if (ok) 0L else 1L)
