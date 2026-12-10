# The function dictionary's functions in this environment, as their
# installed packages define them (tflspec#1075).
#
#   Rscript data-raw/dict/build.R <out.csv>
#
# Run from the package's root, in each environment whose versions are to be
# compared: the minimum (DESCRIPTION's minimums) and the latest.  The file it
# writes is a working file (a CI artifact), not committed; diff.R turns two
# of them into the committed inst/dict/arg_changes.csv.  Columns: package,
# version, fn, arg, pos, default, required, has_dots.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("usage: Rscript data-raw/dict/build.R <out.csv>")
pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
d <- tflspec:::.dict_formals()
utils::write.csv(d, args[[1L]], row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat(sprintf("%d functions of %d packages, %d arguments -> %s\n",
            length(unique(paste(d$package, d$fn))), length(unique(d$package)), nrow(d), args[[1L]]))
