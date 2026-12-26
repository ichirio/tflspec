# The tarball that goes to CRAN: the package without the tests CRAN does not run
# and without the fixtures none of the tests it runs uses.  Nothing is listed
# twice: what is left out follows from tests/testthat/cran-files.txt (the test
# files that run on CRAN, tests/testthat.R).
#
#   Rscript tools/cran-build.R [--out=DIR] [--verify]
#
# Run from the package folder.  The tarball is DIR/tflspec_<version>.tar.gz
# (default: the folder above the package).  The package folder itself is not
# changed: the build is of a copy.
#
# A fixture is used when a string of the code that runs on CRAN names it: every
# string constant (and each part of one split at "/") of the listed test files
# and of every helper file is collected; a file under tests/testthat/fixtures/
# stays when its folder, or its own name, is one of them, from the top down (a
# folder left out takes what is under it).  A path put together at run time
# from pieces none of which is a string of the code (a name read from a file,
# list.files() on a folder) is not found this way; --verify catches that: the
# CRAN set is run from the tarball and from the full package, and the run from
# the tarball must have no failure and the same skips as the full one (a test
# that skips because a file is not there is a failure).
args <- commandArgs(TRUE)
out <- sub("^--out=", "", grep("^--out=", args, value = TRUE))
out <- normalizePath(if (length(out)) out else "..", mustWork = TRUE)
root <- normalizePath(".")
stopifnot(file.exists("DESCRIPTION"), file.exists("tests/testthat/cran-files.txt"))

listed <- readLines("tests/testthat/cran-files.txt")
listed <- listed[nzchar(listed) & !startsWith(listed, "#")]
tdir <- "tests/testthat"
stopifnot(all(file.exists(file.path(tdir, listed))))

# the code that runs on CRAN: the test_that() blocks of the listed files that
# do not skip on CRAN and the code beside them, and the functions that code
# calls, to a fixed point -- by name, in the listed files and in every helper
# file (a function nothing that runs calls is not read: its paths are not used).
# What it reads: the runs of string constants among a call's arguments, as a
# path ("fixtures", "programs-family", "study" -> programs-family/study).
source("tools/cran-common.R")
is_assign <- function(x) is.call(x) && is.name(x[[1L]]) && as.character(x[[1L]]) %in% c("<-", "=")
node_info <- function(e) {
  seqs <- character(); syms <- character()
  walk <- function(x) {
    if (is.call(x)) {
      a <- as.list(x)[-1L]
      isstr <- vapply(a, function(z) !identical(z, quote(expr = )) && is.character(z) && length(z) == 1L && !is.na(z), NA)
      i <- 1L
      while (i <= length(a)) {
        if (!isstr[i]) { i <- i + 1L; next }
        j <- i
        while (j < length(a) && isstr[j + 1L]) j <- j + 1L
        parts <- unlist(strsplit(unlist(a[i:j]), "[/\\\\]"))
        seqs <<- c(seqs, paste(parts[nzchar(parts)], collapse = "/"))
        i <- j + 1L
      }
      ax <- as.list(x)
      for (k in seq_along(ax)) if (!identical(ax[[k]], quote(expr = ))) walk(ax[[k]])
    } else if (is.name(x)) {
      syms <<- c(syms, as.character(x))
    } else if (is.character(x) && length(x) == 1L && !is.na(x)) {
      seqs <<- c(seqs, gsub("^/+|/+$", "", gsub("\\\\", "/", x)))
      syms <<- c(syms, x)   # (a function named by a string: do.call("f"))
    }
  }
  walk(e)
  list(seqs = unique(seqs), syms = unique(syms))
}
helpers <- list.files(tdir, "^helper-.*[.]R$", full.names = TRUE)
nodes <- list()
for (f in c(file.path(tdir, listed), helpers)) {
  txt <- cran_text(f)
  if (!nzchar(txt)) next
  for (e in parse(text = txt, keep.source = FALSE)) {
    fn <- is_assign(e) && is.name(e[[2L]]) && is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function"))
    nodes[[length(nodes) + 1L]] <- c(node_info(e), list(file = basename(f), def = if (fn) as.character(e[[2L]]) else NA_character_,
                                                        root = !fn && !is_assign(e) || (!fn && f %in% file.path(tdir, listed))))
  }
}
reached <- vapply(nodes, function(n) isTRUE(n$root), NA)
repeat {
  syms <- unique(unlist(lapply(nodes[reached], `[[`, "syms")))
  more <- !reached & vapply(nodes, function(n) !is.na(n$def) && n$def %in% syms, NA)
  # (a helper's plain assignment, `x <- value`, is read where it is named too)
  if (!any(more)) break
  reached <- reached | more
}
seqs <- unique(unlist(lapply(nodes[reached], `[[`, "seqs")))
seqs <- sub("^fixtures/", "", seqs[nzchar(seqs)])
seqs <- seqs[nzchar(seqs)]
cat(sprintf("code that runs: %d of %d top-level pieces of the listed files and helpers\n", sum(reached), length(nodes)))

# the staged copy
stage <- file.path(tempfile("cran-build-"), "tflspec")
dir.create(dirname(stage))
file.copy(root, dirname(stage), recursive = TRUE)
file.rename(file.path(dirname(stage), basename(root)), stage)
st_t <- file.path(stage, tdir)
unlink(file.path(stage, c(".git", list.files(stage, "[.]Rcheck$"))), recursive = TRUE)

# the tests that do not run on CRAN, and their snapshots
all_tests <- list.files(st_t, "^test-.*[.]R$")
drop <- setdiff(all_tests, listed)
unlink(file.path(st_t, drop))
snaps <- list.files(file.path(st_t, "_snaps"), full.names = TRUE)
if (length(snaps)) {
  keep_snap <- sub("^test-(.*)[.]R$", "\\1", listed)
  unlink(snaps[!sub("[.]md$", "", basename(snaps)) %in% keep_snap & !dir.exists(snaps)])
  unlink(snaps[dir.exists(snaps) & !basename(snaps) %in% keep_snap], recursive = TRUE)
}

# the fixtures nothing of it names
fx <- file.path(st_t, "fixtures")
size_of <- function(p) sum(file.size(list.files(p, recursive = TRUE, full.names = TRUE, all.files = TRUE)))
fx_before <- if (dir.exists(fx)) size_of(fx) else 0
# a fixture file is used when a run of strings of the code (a path put together
# of literals: "programs-family", "study" ...) is its path from the top down, or
# the front of it (the code reads the folder), or the whole of it
used_path <- function(rel) {
  comp <- strsplit(rel, "/", fixed = TRUE)[[1L]]
  any(vapply(strsplit(seqs, "/", fixed = TRUE), function(s) {
    n <- min(length(s), length(comp))
    n > 0L && identical(s[seq_len(n)], comp[seq_len(n)])
  }, NA))
}
if (dir.exists(fx)) {
  files <- list.files(fx, recursive = TRUE, all.files = TRUE)
  gone <- files[!vapply(files, used_path, NA)]
  unlink(file.path(fx, gone))
  # (folders left empty)
  for (d in rev(list.dirs(fx, recursive = TRUE, full.names = TRUE))) {
    if (!length(list.files(d, all.files = TRUE, no.. = TRUE))) unlink(d, recursive = TRUE)
  }
}
fx_after <- if (dir.exists(fx)) size_of(fx) else 0

cat(sprintf("tests: %d files, %d on CRAN, %d left out\n", length(all_tests), length(listed), length(drop)))
cat(sprintf("fixtures: %.0f KB, %.0f KB kept (%d files)\n", fx_before / 1024, fx_after / 1024,
            length(list.files(fx, recursive = TRUE))))

# the tarball
old <- setwd(dirname(stage))
on.exit(setwd(old), add = TRUE)
res <- system2(file.path(R.home("bin"), "R"), c("CMD", "build", "--no-manual", shQuote("tflspec")),
               stdout = TRUE, stderr = TRUE)
tb <- list.files(".", "^tflspec_.*[.]tar[.]gz$")
stopifnot(length(tb) == 1L)
file.copy(tb, out, overwrite = TRUE)
tb <- file.path(out, tb)
full <- tempfile("cran-build-full-"); dir.create(full)
setwd(full)
system2(file.path(R.home("bin"), "R"), c("CMD", "build", "--no-manual", shQuote(root)), stdout = FALSE, stderr = FALSE)
full_mb <- file.size(list.files(full, "[.]tar[.]gz$", full.names = TRUE)) / 2^20
setwd(dirname(stage))
long <- function(f) { x <- utils::untar(f, list = TRUE); sum(nchar(x, "bytes") > 100L) }
cat(sprintf("%s: %.2f MB, %d paths over 100 bytes (the whole package: %.2f MB, %d)\n", tb, file.size(tb) / 2^20,
            long(tb), full_mb, long(list.files(full, "[.]tar[.]gz$", full.names = TRUE))))
if ("--verify" %in% args) {
  ver <- file.path(root, "tools", "cran-verify.R")
  status <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(ver), shQuote(tb), shQuote(root)))
  if (!identical(status, 0L)) quit(status = 1L)
}
invisible(tb)
