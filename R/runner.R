#' The runner of a study's official runs
#'
#' The code of the runner a study's official runs use: base R, so the
#' study's programs run without tflspec.  It makes a batch folder
#' `runs/batch_<date>-<time>_<definition>/`, copies the study's `programs/`, `spec/`,
#' `input/`, `study.yml` and `renv.lock` into it, and runs the programs there:
#' what they make lands in the folder's own `output/` and `logs/`, never in
#' the study's.  The data are read through the data root (`run_paths.R`).  The
#' folder holds three entry files (`autoexec_all.R`, `autoexec_ard.R`,
#' `autoexec_report.R`) that run it again elsewhere (never in place in a
#' study's `runs/`) and, at the end, `issues.csv` and a `batch.txt` ending
#' in `Verified : yes`.  Each ARD program saves its report's ARD to its own
#' file (`output/ard/report/<id>.rds`, a fixed place); at the end of a run
#' that made ARDs the runner calls the study's `collect_ard()`
#' (`programs/study_helpers.R`) once, which writes the study ARD
#' (`output/ard/ard.rds`) and `ard_status.csv`.  A study with no `renv.lock` gets one in the folder
#' at the first run's end: the packages the programs name and what they
#' need, at the versions installed, with where each came from (a GitHub
#' package's commit), so `renv::restore()` installs them where the folder
#' is run again; tflspec is in it only when a program calls it.  A study's
#' own `renv.lock` is copied as it is, and a package the programs use that
#' it lacks is a warning in `issues.csv`.  A path outside the study that a run would read
#' stops it before any folder is made.  `tfl_runner_file()` is the path of the runner file shipped with
#' tflspec.  `tfl_runner_code()` returns the code of a study's `batch.R`
#' without its banner and without the call that starts a run (whoever
#' starts the run adds it: `tfl_run_command()` in the study, the batch folder's
#' `autoexec_*.R` files):
#' the lists of the study's programs, written as R, then the runner's lines.
#'
#' The manifest is a named list; every element is required.  Character
#' vectors are never `NA`.
#'
#' * `root` -- the folder of the runs (a string).
#' * `study` -- the study's id (study.yml's `study_id`), written into each
#'   run's batch.txt: [tfl_run_index()] counts only the runs of its study.
#' * `spec` -- the study's spec folder (a string).
#' * `spec_md5` -- the stamp of the spec the programs were made from (a
#'   string, [tfl_spec_stamp()]): the runner refuses an official run when the
#'   spec's stamp is another.  batch.txt records it as `Spec`.
#' * `programs` -- a list `list(ard = , tfl = )` of the programs, each a
#'   character vector of paths, in the order they run.
#' * `ard_outputs` -- a named character vector: the ARD program's file name
#'   (a name of `programs$ard`'s files) -> the output it makes.
#' * `report_ids` -- a named character vector: a report program (an element of
#'   `programs$tfl`) -> its output id.
#' * `needs` -- a named list: a report program -> a character vector of the
#'   reports whose ARD it reads.  `list()` for none.
#' * `unresolved` -- a named character vector: a report program -> why the
#'   ARD it reads cannot be worked out (a run that selects it does not
#'   start).  `character()` for none.
#' * `runs` -- an unnamed list of the study's run definitions, each a list
#'   `list(name = , reports = , mode = , copy_data = , problem = )`: the name,
#'   the output ids it selects (resolved: `all` expanded), `mode` (`"all"`
#'   or `"ard"`), `copy_data` (`TRUE` or `FALSE`) and `problem` (`""`, or why
#'   the definition cannot run: the text of [tfl_check_runs()]).  The runner
#'   starts an official run with `--run=<name>` (or, when the study has one
#'   definition, with no argument), refuses a definition whose `problem` is
#'   not `""`, a name that breaks the name rule, and a listed id with no
#'   program.  `list()` for none.
#' * `outputs` -- a named list: a report program -> the files it makes.
#' * `support` -- a list `list(ard = , tfl = , all = )` of character vectors:
#'   the files kept with the code of a run.
#' * `data` -- a named list: a program -> the data files it reads.  `list()`
#'   for none.
#' * `data_vars` -- a named character vector: a data catalog path -> the
#'   data-folder variable (`path_adam`) the generated code reads it through,
#'   or `""` when no variable maps it.  A path of `data` that no variable maps
#'   stops the run, except the files of `input/ard/`.  `character()` for none.
#' * `data_dirs` -- a named character vector: the layout key -> the study's data
#'   folder (`c(adam = "data/adam", sdtm = "data/sdtm", other = "data/other")`),
#'   copied with `--data`; a string in the study's code that starts with one
#'   stops the run (it bypasses the data root).  The names are used in the
#'   message for a data path that no folder maps.
#' * `sources` -- the files the study's keys `source` name; each must lie
#'   inside `programs/`, `spec/` or `input/`.  `character()` for none.
#' * `check_code` -- the study's own code files that the user writes
#'   (`company_setup.R`, `study_user.R`, `programs/ard/functions/*.R`; not the
#'   generated `study_helpers.R`) the runner scans before the run.  What is
#'   scanned: the string constants of the code.  What stops the run, naming
#'   file and line: a string with the shape of an absolute path (`/dir/`,
#'   `//server/`, `C:/`, `~/`, either slash), a string that holds a separator
#'   and a `..` segment (`"../x"`), or a string that starts with a data folder
#'   (case and repeated slashes ignored).  Other strings (`"/N"`, `"N:"`, `".."`
#'   alone) pass.  A line that is not a path is marked by ending it with the
#'   comment `# tfl: not a path`; that line is not scanned.  The scan cannot
#'   prove there is no such path (`paste()` and `getOption()` escape it).
#' * `kind` -- `"run"` (an official run) or `"preview"`.  batch.txt records it;
#'   only a `"run"` ends in `Verified : yes`.
#' * `paths` -- a named list with optional elements `data` (a named character
#'   vector, dataset -> file; a preview reads these outside the study),
#'   `company_setup`, `study_user` and `output` (strings); `list()` when not
#'   used.  A `kind` of `"run"` takes none.  `company_setup`, `study_user` and
#'   `output` are checked and written but used by the preview (a later
#'   change); the runner reads only `data` today.
#'
#' The end record.  A program's `status` is `ERROR` when its exit status is
#' not 0, or when it has an error-level issue from any source (a log line, an
#' error stored in the ARD, a condition of class error, a declared output
#' not made).  An `ERROR` program with no error issue gets one, from the log,
#' "the program ended with status N; see <log>".  The log patterns match R's
#' own prefixes in English and Japanese.  `errors` in run.csv, `Errors :` and
#' `N of M program(s) without error` in batch.txt follow the same rule, and
#' the runner ends with status 1 when any program is `ERROR`.
#'
#' @param manifest The named list above.  A missing or wrong element stops
#'   with a message that names it.
#' @return `tfl_runner_code()`: the code, one element per line.
#'   `tfl_runner_file()`: the path of the runner file (`""` if tflspec is not
#'   installed with it).
#' @examples
#' m <- list(
#'   root = "runs", study = "S-1", spec = "spec",
#'   spec_md5 = "0123456789abcdef0123456789abcdef",
#'   programs = list(ard = "programs/ard/ard_t1.R", tfl = "programs/tfl/t1.R"),
#'   ard_outputs = c(ard_t1.R = "T-1"), report_ids = c(`programs/tfl/t1.R` = "T-1"),
#'   needs = list(), unresolved = character(),
#'   runs = list(list(name = "Main", reports = c("T-1", "T-2"), mode = "all",
#'                    copy_data = FALSE, problem = "")),
#'   outputs = list(`programs/tfl/t1.R` = "output/tfl/t1.rtf"),
#'   support = list(ard = character(), tfl = character(), all = character()),
#'   data = list(), data_vars = character(), data_dirs = c(adam = "data/adam"),
#'   sources = character(), check_code = character(), kind = "run",
#'   paths = list())
#' head(tfl_runner_code(m), 8)
#' @export
tfl_runner_code <- function(manifest) {
  .runner_check(manifest)
  m <- manifest
  q <- function(x) encodeString(x, quote = "\"")
  bq <- function(x) encodeString(x, quote = "`")
  vec <- function(v, names = NULL, indent = "  ") {
    if (!length(v)) return("character()")
    s <- q(v)
    if (!is.null(names)) s <- paste(bq(names), "=", s)
    paste0("c(\n", paste0(indent, s, collapse = ",\n"), ")")
  }
  vlist <- function(...) {
    v <- list(...)
    paste0("list(\n", paste0("  ", names(v), " = ",
                             vapply(v, vec, "", indent = "    "),
                             collapse = ",\n"), "\n)")
  }
  # (an empty vector is character(): c() would be NULL)
  inline <- function(v) {
    if (!length(v)) return("character()")
    paste0("c(", paste(q(v), collapse = ", "), ")")
  }
  # a named list of vectors: one element per line, `name` = c(...)
  nlist <- function(l, one) {
    if (!length(l)) return("list()")
    paste0("list(\n", paste0("  ", bq(names(l)), " = ", vapply(l, one, ""),
                             collapse = ",\n"), ")")
  }
  runs_code <- if (!length(m$runs)) "list()" else {
    one <- vapply(m$runs, function(e) {
      paste0("  list(name = ", q(e$name), ", reports = ", inline(e$reports),
             ", mode = ", q(e$mode), ", copy_data = ",
             if (isTRUE(e$copy_data)) "TRUE" else "FALSE",
             ", problem = ", q(e$problem), ")")
    }, "")
    paste0("list(\n", paste(one, collapse = ",\n"), ")")
  }
  paths_code <- if (!length(m$paths)) "list()" else {
    one <- vapply(names(m$paths), function(k) {
      if (identical(k, "data")) vec(unname(m$paths$data), names(m$paths$data), indent = "    ")
      else q(m$paths[[k]])
    }, "")
    paste0("list(\n", paste0("  ", bq(names(m$paths)), " = ", one, collapse = ",\n"), ")")
  }
  c("# ---- the study's programs, in the order they run ---------------------------",
    paste0(".batch_root <- ", q(m$root)),
    paste0(".batch_study <- ", q(m$study)),
    paste0(".batch_spec <- ", q(m$spec)),
    "# the stamp of the spec these programs were made from (tfl_spec_stamp())",
    paste0(".batch_stamp <- ", q(m$spec_md5)),
    paste0(".batch_programs <- ", vlist(ard = m$programs$ard,
                                        tfl = m$programs$tfl)),
    "# the output each ARD program makes",
    paste0(".batch_ard_outputs <- ", vec(unname(m$ard_outputs),
                                         names(m$ard_outputs))),
    "# the output each report program makes",
    paste0(".batch_report_ids <- ", vec(unname(m$report_ids),
                                        names(m$report_ids))),
    "# a report program -> the reports whose ARD it reads (a run that selects",
    "# the report but not these reports does not start)",
    paste0(".batch_needs <- ", nlist(m$needs, function(v) vec(v, indent = "    "))),
    "# a report program -> why the ARD it reads cannot be worked out (a run",
    "# that selects it does not start)",
    paste0(".batch_unresolved <- ", vec(unname(m$unresolved), names(m$unresolved))),
    "# the run definitions (spec/runs.yml): name, the reports it selects, its options,",
    "# and `problem` (\"\", or why it cannot run)",
    paste0(".batch_runs <- ", runs_code),
    "# what each report program makes",
    paste0(".batch_outputs <- ", nlist(m$outputs, inline)),
    "# kept with the code of a run",
    paste0(".batch_support <- ", vlist(ard = m$support$ard, tfl = m$support$tfl,
                                       all = m$support$all)),
    "# the data files each program reads (the data catalog's; --data keeps them)",
    paste0(".batch_data <- ", nlist(m$data, inline)),
    "# a catalog path -> the data-folder variable that reads it (\"\": none)",
    paste0(".batch_data_vars <- ", vec(unname(m$data_vars), names(m$data_vars))),
    "# the data folders: copied with --data; no string of the code may start with one",
    paste0(".batch_data_dirs <- ", vec(unname(m$data_dirs), names(m$data_dirs))),
    "# the files the study's keys `source` name: inside programs/, spec/ or input/",
    paste0(".batch_sources <- ", inline(m$sources)),
    "# the study's own code, scanned for paths outside the folder",
    paste0(".batch_check_code <- ", inline(m$check_code)),
    "# run or preview",
    paste0(".batch_kind <- ", q(m$kind)),
    "# a preview's files outside the study (data, company_setup, study_user, output)",
    paste0(".batch_paths <- ", paths_code),
    .runner_pkg_lines(),
    "",
    readLines(tfl_runner_file(), warn = FALSE, encoding = "UTF-8"))
}

#' @rdname tfl_runner_code
#' @export
tfl_runner_file <- function() {
  system.file("batch", "runner.R", package = "tflspec")
}

# The manifest tfl_runner_code() takes: every field there, of its type, and the
# names agreeing with each other.  Stops with a message naming the field.
.runner_fields <- c("root", "study", "spec", "spec_md5", "programs", "ard_outputs", "report_ids",
                    "needs", "unresolved", "runs", "outputs", "support", "data",
                    "data_vars", "data_dirs", "sources", "check_code", "kind", "paths")

.runner_check <- function(manifest) {
  bad <- function(field, what) {
    stop("tfl_runner_code(): `manifest$", field, "` ", what, call. = FALSE)
  }
  is_chr <- function(x) is.character(x) && !anyNA(x)
  is_str <- function(x) is_chr(x) && length(x) == 1L && nzchar(x)
  named <- function(x) !is.null(names(x)) && !anyNA(names(x)) &&
    all(nzchar(names(x))) && !anyDuplicated(names(x))
  if (!is.list(manifest) || is.data.frame(manifest) ||
      (length(manifest) && !named(manifest))) {
    stop("tfl_runner_code(): `manifest` must be a named list.", call. = FALSE)
  }
  miss <- setdiff(.runner_fields, names(manifest))
  if (length(miss)) bad(miss[[1L]], "is missing.")
  extra <- setdiff(names(manifest), .runner_fields)
  if (length(extra)) bad(extra[[1L]], "is not a field of the manifest.")
  m <- manifest
  for (f in c("root", "study", "spec", "spec_md5")) {
    if (!is_str(m[[f]])) bad(f, "must be one non-empty string.")
  }
  p <- m$programs
  if (!is.list(p) || !all(c("ard", "tfl") %in% names(p))) {
    bad("programs", "must be a list with `ard` and `tfl`.")
  }
  for (f in c("ard", "tfl")) {
    if (!is_chr(p[[f]])) {
      bad("programs", paste0("`", f, "` must be a character vector."))
    }
  }
  named_chr <- function(f) {
    x <- m[[f]]
    if (!is_chr(x) || (length(x) && !named(x))) {
      bad(f, "must be a named character vector (unique names).")
    }
  }
  named_lst <- function(f) {
    x <- m[[f]]
    if (!is.list(x) || !all(vapply(x, is_chr, NA)) ||
        (length(x) && !named(x))) {
      bad(f, "must be a named list of character vectors (unique names).")
    }
  }
  named_chr("ard_outputs")
  named_chr("report_ids")
  named_chr("unresolved")
  named_chr("data_vars")
  named_chr("data_dirs")
  for (f in c("sources", "check_code")) {
    if (!is_chr(m[[f]])) bad(f, "must be a character vector.")
  }
  if (!is_str(m$kind) || !m$kind %in% c("run", "preview")) {
    bad("kind", "must be \"run\" or \"preview\".")
  }
  pa <- m$paths
  if (!is.list(pa) || is.data.frame(pa) || (length(pa) && !named(pa)) ||
      !all(names(pa) %in% c("data", "company_setup", "study_user", "output"))) {
    bad("paths", paste("must be a named list with elements among `data`,",
                       "`company_setup`, `study_user` and `output`."))
  }
  for (k in intersect(names(pa), c("company_setup", "study_user", "output"))) {
    if (!is_str(pa[[k]])) bad("paths", paste0("`", k, "` must be one non-empty string."))
  }
  if ("data" %in% names(pa) &&
      (!is_chr(pa$data) || (length(pa$data) && !named(pa$data)))) {
    bad("paths", "`data` must be a named character vector (dataset -> file).")
  }
  if (identical(m$kind, "run") && length(pa)) {
    bad("paths", "must be list() for a kind of \"run\".")
  }
  named_lst("needs")
  # the run definitions: the shape only (what is wrong with one is `problem`,
  # which the runner prints)
  r <- m$runs
  if (!is.list(r) || is.data.frame(r) || !is.null(names(r))) {
    bad("runs", "must be an unnamed list of definitions.")
  }
  flds <- c("name", "reports", "mode", "copy_data", "problem")
  for (i in seq_along(r)) {
    e <- r[[i]]
    if (!is.list(e) || is.data.frame(e) || is.null(names(e)) || anyDuplicated(names(e)) ||
        !setequal(names(e), flds)) {
      bad("runs", paste0("entry ", i, " must be a named list with ",
                         paste(flds, collapse = ", "), "."))
    }
    for (f in c("name", "mode", "problem")) {
      if (!is_chr(e[[f]]) || length(e[[f]]) != 1L) {
        bad("runs", paste0("entry ", i, ": `", f, "` must be one text."))
      }
    }
    if (!is_chr(e$reports)) bad("runs", paste0("entry ", i, ": `reports` must be a character vector."))
    if (!is.logical(e$copy_data) || length(e$copy_data) != 1L || is.na(e$copy_data)) {
      bad("runs", paste0("entry ", i, ": `copy_data` must be TRUE or FALSE."))
    }
  }
  named_lst("outputs")
  named_lst("data")
  s <- m$support
  if (!is.list(s) || !all(c("ard", "tfl", "all") %in% names(s)) ||
      !all(vapply(s[c("ard", "tfl", "all")], is_chr, NA))) {
    bad("support", paste("must be a list with character vectors `ard`,",
                         "`tfl` and `all`."))
  }
  # the runner finds an ARD program's output by its file name: one name, one
  # program
  d <- basename(p$ard)[duplicated(basename(p$ard))]
  if (length(d)) {
    bad("programs", paste0("`ard` has two programs named ", d[[1L]], "."))
  }
  # the names agree
  not_in <- function(x, set) setdiff(x, set)
  d <- not_in(names(m$ard_outputs), basename(p$ard))
  if (length(d)) {
    bad("ard_outputs", paste0("names an ARD program that is not in ",
                              "`programs$ard`: ", d[[1L]], "."))
  }
  for (f in c("report_ids", "needs", "unresolved", "outputs")) {
    d <- not_in(names(m[[f]]), p$tfl)
    if (length(d)) {
      bad(f, paste0("names a program that is not in `programs$tfl`: ",
                    d[[1L]], "."))
    }
  }
  d <- not_in(p$tfl, names(m$report_ids))
  if (length(d)) {
    bad("report_ids", paste0("has no output for the program ", d[[1L]], "."))
  }
  d <- not_in(p$tfl, names(m$outputs))
  if (length(d)) {
    bad("outputs", paste0("has no files for the program ", d[[1L]], "."))
  }
  if (!file.exists(tfl_runner_file()) || !nzchar(tfl_runner_file())) {
    stop("tfl_runner_code(): the runner file is not installed.", call. = FALSE)
  }
  invisible(TRUE)
}
