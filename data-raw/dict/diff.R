# The committed differences of the function dictionary's functions between
# the oldest supported versions and the latest (tflspec#1075).
#
#   Rscript data-raw/dict/diff.R <latest.csv> <oldest.csv> [<oldest2.csv> ...]
#
# Each file is build.R's from one environment.  The oldest versions may come
# from more than one environment (they cannot always be installed together):
# each package is taken from the one with its lowest version.  A row is an
# argument (or a function, `arg` empty) the oldest and the latest do not
# share; a function that did not change has no row.  Writes
# inst/dict/arg_changes.csv; never edited by hand: run this again, and
# commit the file when it changes.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L) stop("usage: Rscript data-raw/dict/diff.R <latest.csv> <oldest.csv> [<oldest2.csv> ...]")
out <- file.path("inst", "dict", "arg_changes.csv")
# (base R only: the CI job that compares runs it without the package's
# dependencies)
dict <- new.env()
sys.source(file.path("R", "dict_formals.R"), envir = dict)
rd <- function(f) utils::read.csv(f, colClasses = "character", na.strings = character(), encoding = "UTF-8")
oldest <- dict$.dict_oldest(lapply(args[-1L], rd))
d <- dict$.dict_arg_changes(oldest, rd(args[[1L]]))
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
utils::write.csv(d, out, row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat(sprintf("%d differences -> %s\n", nrow(d), out))
