# The study's reports read once for a pass over its reports.
#
# A check that goes report by report -- tfl_check_spec() (its data checks,
# and with `build = TRUE` each report built), the AI's
# check of its drafts -- read the study's reports (tfl_read_outputs()) again
# for each report: in each report's ARD definition (.ard_spec_of_study()),
# its data paths, a listing's records.  Every report read once for each
# report: N^2 reads, about 11 s a draft with 100 AI drafts.  In a pass
# (.outputs_once_open() ... .outputs_once_close()) the read is done once and
# kept for the rest of the pass:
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
.outputs_once$any_record <- list()
.outputs_once$override <- NULL

# Open the keep for a pass: TRUE when this call opened it (and closes it,
# `on.exit(.outputs_once_close())`), FALSE inside a pass already open (the
# outer pass's keep is used)
.outputs_once_open <- function() {
  if (isTRUE(.outputs_once$on)) return(FALSE)
  .outputs_once$on <- TRUE
  .outputs_once$entries <- list()
  .outputs_once$any_record <- list()
  TRUE
}

.outputs_once_close <- function() {
  .outputs_once$on <- FALSE
  .outputs_once$entries <- list()
  .outputs_once$any_record <- list()
  .outputs_once$override <- NULL
  invisible()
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
      return(.outputs_once_override(e$value))
    }
  }
  conditions <- list()
  keep <- function(cnd) conditions[[length(conditions) + 1L]] <<- cnd
  value <- withCallingHandlers(read(), warning = keep, message = keep)
  .outputs_once$entries <- c(.outputs_once$entries,
                             list(list(key = key, value = value, conditions = conditions)))
  .outputs_once_override(value)
}

# Reports as the caller holds them (tfl_check_findings(reports =): edits not
# saved yet) stand in the pass for the files' reports of the same id, and
# join them when the id is new; the keep itself is the files' read
.outputs_once_override <- function(value) {
  ov <- .outputs_once$override
  if (length(ov)) value[names(ov)] <- ov
  value
}

# Whether a report has the subjects with a record (.any_record_rows(): `f`,
# a function of no arguments, resolves the report and asks), kept in a pass
# under the hash of the report and the study as given: each draft's ARD
# definitions (its data paths, code, objects, build) asked it again for the
# same report, a template report resolved each time (tflspec#1357).  The
# memo lives as long as the pass, as the reports' read above.
.any_record_once <- function(o, study, f) {
  if (!isTRUE(.outputs_once$on)) return(f())
  key <- rlang::hash(list(o, study))
  v <- .outputs_once$any_record[[key]]
  if (!is.null(v)) return(v)
  v <- f()
  .outputs_once$any_record[[key]] <- v
  v
}
