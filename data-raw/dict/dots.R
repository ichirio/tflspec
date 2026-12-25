# What each function's `...` is (tflspec#1075, 1-20-4-3..4): proposes the
# `auto` rows of inst/dict/dots.csv from the installed packages -- a walk of
# the function's body, its check_dots_*() calls and the help's \item{...} --
# and keeps every `confirmed` row as it is.
#
#   Rscript data-raw/dict/dots.R
#
# Run from the package's root with the latest versions installed; commit
# the file when it changes.  A person confirms (status: confirmed, a note
# saying why) only a row whose kind changes what a check or the GUI does.
pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
out <- file.path("inst", "dict", "dots.csv")
rd <- function(f) {
  d <- utils::read.csv(f, colClasses = "character", na.strings = character(), encoding = "UTF-8")
  d[] <- lapply(d, function(v) ifelse(is.na(v), "", v))
  d
}
old <- if (file.exists(out)) rd(out) else tflspec:::.dict_dots_empty()
d <- tflspec:::.dict_dots_merge(old, tflspec:::.dict_dots_propose())
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
utils::write.csv(d, out, row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat(sprintf("%d functions with `...` (%d confirmed) -> %s\n", nrow(d), sum(d$status == "confirmed"), out))
print(table(d$kind))
