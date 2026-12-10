# The committed differences of the function dictionary's functions between
# the oldest supported versions and the latest (tflspec#1075).
#
#   Rscript data-raw/dict/diff.R <min.csv> <latest.csv> [inst/dict/arg_changes.csv]
#
# <min.csv> and <latest.csv> are build.R's files from the two environments.
# A row is an argument (or a function, `arg` empty) one of them has and the
# other does not; a function that did not change has no row.  Never edited
# by hand: run this again, and commit the file when it changes.
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% 2:3) stop("usage: Rscript data-raw/dict/diff.R <min.csv> <latest.csv> [out.csv]")
out <- if (length(args) == 3L) args[[3L]] else file.path("inst", "dict", "arg_changes.csv")
# (base R only: the CI job that compares runs it without the package's
# dependencies)
dict <- new.env()
sys.source(file.path("R", "dict_formals.R"), envir = dict)
rd <- function(f) utils::read.csv(f, colClasses = "character", na.strings = character(), encoding = "UTF-8")
d <- dict$.dict_arg_changes(rd(args[[1L]]), rd(args[[2L]]))
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
utils::write.csv(d, out, row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat(sprintf("%d differences -> %s\n", nrow(d), out))
