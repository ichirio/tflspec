# The study's reports read once for a pass over its reports.
#
# A check that builds report by report (.check_build_rows(): tfl_check_build(),
# tfl_check_spec(build = TRUE), the AI's check of its drafts) reads the
# study's reports (tfl_read_outputs()) again in each report's ARD build
# (.ard_spec_of_study(), the data paths, a listing's records): every report
# read once for each report built, N^2 reads.  Inside .with_outputs_read_once()
# the read is done once and kept for the rest of the pass:
#   - the keep lives as long as the outer call (no memo across calls, so it
#     cannot go stale between two checks);
#   - its key is the reports' folder, `skip_bad`, the files with their md5
#     and the `tflspec.*` options the sheets' memo counts (R/sheets_memo.R):
#     a file changed in the pass is read again;
#   - a read that stops is not kept (the next one stops again, as before);
#   - the warnings and messages the read gave are given again, in the same
#     order, each time it is taken from the keep: a caller sees what it saw
#     before.

.outputs_once <- new.env(parent = emptyenv())
.outputs_once$on <- FALSE
.outputs_once$entries <- list()

# `expr` with the study's reports read once (nested: the outer pass's keep)
.with_outputs_read_once <- function(expr) {
  if (isTRUE(.outputs_once$on)) return(expr)
  .outputs_once$on <- TRUE
  .outputs_once$entries <- list()
  on.exit({
    .outputs_once$on <- FALSE
    .outputs_once$entries <- list()
  }, add = TRUE)
  expr
}

.outputs_once_key <- function(dir, skip_bad) {
  out_dir <- .outputs_dir(dir)
  files <- list.files(out_dir, "\\.ya?ml$", recursive = TRUE, full.names = TRUE)
  op <- options()
  op <- op[grepl("^tflspec[.]", names(op)) & !names(op) %in% .sheets_memo_skip]
  op <- op[order(names(op))]
  list(dir = normalizePath(out_dir, "/", mustWork = FALSE), skip_bad = isTRUE(skip_bad),
       files = files, md5 = unname(tools::md5sum(files)), options = rlang::hash(op))
}

# tfl_read_outputs()'s read (`read`, a function of no arguments): kept in a
# pass, its warnings and messages given again on each use
.outputs_read_once <- function(dir, skip_bad, read) {
  if (!isTRUE(.outputs_once$on)) return(read())
  key <- .outputs_once_key(dir, skip_bad)
  for (e in .outputs_once$entries) {
    if (identical(e$key, key)) {
      for (cnd in e$conditions) {
        if (inherits(cnd, "warning")) warning(cnd) else message(cnd)
      }
      return(e$value)
    }
  }
  conditions <- list()
  keep <- function(cnd) conditions[[length(conditions) + 1L]] <<- cnd
  value <- withCallingHandlers(read(), warning = keep, message = keep)
  .outputs_once$entries <- c(.outputs_once$entries,
                             list(list(key = key, value = value, conditions = conditions)))
  value
}
