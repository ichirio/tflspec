# The study's sheets, read once while its files stay as they are.
#
# tfl_sheets_from_yaml() (the bridge from the layers to the sheets) is the slow
# part of .ard_spec_of_study(), and a caller that goes report by report
# (each report's definition in turn: the checks of a whole study)
# used to run it again for each one.  The sheets are kept here for the last
# few studies, under a key of everything the read depends on:
#   - the study folder, its normalised path;
#   - every file the read opens: study.yml and each .yml/.yaml/.R file under
#     spec/ (defaults, data, toc, patterns, styles, templates, the reports),
#     the reports' folder too when `tflspec.outputs_dir` puts it elsewhere --
#     the names and the md5 of each (a file changed to the same size and the
#     same modification time is a miss);
#   - the options that change what is read (`tflspec.*`, but not the ones
#     only the generated code reads or a read sets for a moment).
# Not in the key: a file a template's R code reads by itself, and the
# installed packages (the memo lives in one session).  An error is not kept.
# A hit does not repeat the warnings the read gave.

.sheets_memo <- new.env(parent = emptyenv())
.sheets_memo$entries <- list()
.sheets_memo$runs <- 0L
.sheets_memo_keep <- 3L

# options a read of the sheets does not depend on (the code's, or set for a
# moment while a template file is read)
.sheets_memo_skip <- unname(.code_context_options[.code_context_text_only])

.sheets_memo_key <- function(dir, skip = .sheets_memo_skip, reports = TRUE) {
  dir <- normalizePath(dir, "/", mustWork = FALSE)
  spec <- normalizePath(.spec_dir(dir), "/", mustWork = FALSE)
  outs <- normalizePath(.outputs_dir(dir), "/", mustWork = FALSE)
  lf <- function(d) {
    list.files(d, "[.](ya?ml|[Rr])$", recursive = TRUE, full.names = TRUE)
  }
  files <- c(.study_path("study", dir), lf(spec))
  if (!startsWith(outs, paste0(spec, "/"))) files <- c(files, lf(outs))
  # (`reports = FALSE`: not the reports' files -- the reports are in the key as objects)
  if (!reports) files <- files[!startsWith(normalizePath(files, "/", mustWork = FALSE), paste0(outs, "/"))]
  files <- sort(unique(normalizePath(files, "/", mustWork = FALSE)))
  op <- options()
  op <- op[grepl("^tflspec[.]", names(op)) & !names(op) %in% skip]
  op <- op[order(names(op))]
  list(dir = dir, outs = outs, files = files,
       md5 = unname(vapply(files, function(f) if (file.exists(f)) .fp_file_md5_kept(f) else NA_character_, "")),
       options = rlang::hash(op))
}

# The study's sheets (tfl_sheets_from_yaml(dir)), from the memo when the key
# is the same.
.sheets_of_study <- function(dir) {
  key <- .sheets_memo_key(dir)
  for (e in .sheets_memo$entries) {
    if (identical(e$key, key)) return(e$sheets)
  }
  sheets <- tfl_sheets_from_yaml(dir, templates = "expand")
  .sheets_memo$runs <- .sheets_memo$runs + 1L
  # (the same folder once, the last few folders)
  old <- Filter(function(e) !identical(e$key$dir, key$dir), .sheets_memo$entries)
  .sheets_memo$entries <- utils::head(c(list(list(key = key, sheets = sheets)), old),
                                      .sheets_memo_keep)
  sheets
}

# The sheets of the reports `ids` alone (a report asked for by its id,
# tfl_build_ard(), tfl_ard_code()): list(outputs = , sheets = ), or NULL when
# a report is not found by its own file (a second file of its id, a file of
# another name: the whole study's sheets, as before).  Kept for the last few
# reports under the same key as the study's sheets (every file the read
# opens, by md5, and the options), the ids and the study as given.
.sheets_one_keep <- 8L
.sheets_memo$one <- list()

.sheets_of_reports <- function(study, ids) {
  outs <- .read_outputs_some(study$dir, ids)
  if (is.null(outs)) return(NULL)
  key <- list(.sheets_memo_key(study$dir), ids = ids, study = rlang::hash(unclass(study)))
  for (e in .sheets_memo$one) {
    if (identical(e$key, key)) return(list(outputs = outs, sheets = e$sheets))
  }
  sheets <- tfl_sheets_from_spec(study, outs, templates = "expand")
  .sheets_memo$runs <- .sheets_memo$runs + 1L
  .sheets_memo$one <- utils::head(c(list(list(key = key, sheets = sheets)), .sheets_memo$one),
                                  .sheets_one_keep)
  list(outputs = outs, sheets = sheets)
}
