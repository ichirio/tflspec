#' Check a study's SPEC against the packages installed: one call
#'
#' Everything tflspec can say about a study's reports before their programs
#' run, in one table, each row at one of three levels:
#'
#' * `error`: the file cannot be read as a SPEC (its YAML, or a key or a
#'   value the schema does not have, an analysis the ARD definition
#'   refuses): the report cannot be copied into the study;
#' * `warning`: the SPEC reads, but a program that runs cannot be written
#'   from it (the ARD program or the table's code stops; a content
#'   function the installed rtfreporter does not have yet; with `adam`, a
#'   `!=` condition that drops the rows where its variable is NA; a
#'   table whose header N and counts give a subject different groups; a
#'   report's own code list, for a column the study's `adam_meta` maps,
#'   with a code the define's code list does not have, `part`
#'   `"codelists"` -- codes compared, not labels);
#' * `note`: the program is written all the same -- an argument the
#'   installed cards / cardx does not know, a version to look at.
#'
#' A report with no `error` and no `warning` row has its program written
#' (with `build = FALSE` the check does not run it, and does not read the
#' data: a wrong variable or value shows only in a build, `build = TRUE`).  What the AI
#' marked to confirm (`ai: confirm`, `tflplanner::tfl_ai_confirm()`) is a row of level
#' `check`, apart from the three: it does not keep a report from being
#' adopted.  [tfl_check_reports()] gives the three levels a report at a
#' time, with its confirms; [tfl_check_fix_text()] writes, for a report at
#' `error` or `warning`, the text to paste into the agent's chat.
#'
#' Each report is read and checked on its own: a file that cannot be read
#' is an `error` of that report (by its file's name) and stops no other.
#' The checks: each report's ARD definition against the installed cards /
#' cardx ([tfl_ard_spec()], written as its program, [tfl_ard_code()]), its
#' content items against the schema and the installed rtfreporter
#' ([tfl_schema_check()], the items of an appended part too; its code
#' written, [tfl_content_code()]), and a figure's design against the
#' installed ggplot2 and the version it is written for, and the names its fields give
#' ([tfl_output_objects()]): a field that names an object made below it,
#' a figure's field that names an object nothing above its content makes
#' (`wrap_plots`'s `plots`, `ggsurvfit`'s `x`, a `data` or a `fit`), and a
#' name given twice in a report or that is a study dataset's or a
#' function's are errors (`part` `"names"` for the last two); an object
#' the report names and nothing uses is a note.  The study's code lists a
#' report names itself ([tfl_study_refs()]: a code list `{list: X}`, a code
#' its `codes:` picks, a `study$codelists$X` in its own R text) are looked
#' up in the study's (`spec/defaults.yml` `codelists:`): one the study has
#' not got is an `error`, `part` `"codelists"`, `item` the variable or the
#' place of the R text; a report whose code lists name one gets no other
#' check (each would stop on it).  A template's default reference is not
#' the report's and is not checked: a list the study has not got is left
#' out of it.  A list the study has with no code is empty: a reference to
#' it is an error too, saying so.  The study's lists themselves (when
#' every report is checked; `output_id` `NA`, `part` `"study"`, `item`
#' `"codelists: <list>"`): a code twice is an `error` (the study reads its
#' first label and still opens), a code that is a number in the YAML (an
#' unquoted `01`) a `warning` to quote it.  With `adam`, a report that uses
#' text variables the study has no code list of (an analysis's `by`, a
#' categorical analysis's `variables`) and no number variable for (`SEXN` for
#' `SEX`) gets one `note`, `part` `"codelists"`, `item` the variables: their
#' order is not set by a code list.  One more `note` for the study (`output_id`
#' `NA`, `part` `"study"`, `item` `"codelists: <variables>"`) names all the
#' variables the checked reports use with no list, those with a number
#' variable too: a value nobody has does not appear.  No note for a number, a
#' factor, or a variable with a list of the study, the series, the report or
#' the define.  With `adam`, a `warning` (`part` `"ard"`) for a condition of a
#' data row, an analysis or a row of `t_event`'s `events` (a template's default
#' too) that compares a text variable with `==`, `!=` or `%in%` and whose values
#' neither the data nor the variable's code list (the report's, else the
#' study's) has: it keeps no row, and the message says which values there are.
#' Not said for a form other than these, a variable a step of the report makes,
#' a `Y` where the data has only `N` and blanks, or several values when one is
#' known.  With `adam`, an `error` (`part` `"ard"`) for a condition, as R or as a
#' map, that reads a variable the data lack, with the nearest name there is; said only where the
#' columns are known (no `code`, `then` or `keep` step on the way, nothing outside the data like
#' `x$y` or `pkg::f`); and a `note` for a blank asked for (`~`) of a variable that
#' has none in the data.  A report that gives a value to a condition argument of its template
#' (`where`, `subject_where`, every `input: condition`) and does not read a variable the template's
#' own default condition reads gets a `warning` (`part` `"template"`) that shows the
#' default no longer applied (`TRTEMFL == "Y"`); the replacing itself stays.  The packages' installed versions come with it, as an attribute.  A GUI's check button and the AI's run call it.
#'
#' A table's column header N: a header text with `{n}` (and no `values` of
#' its own) takes each column's N from the report's `BIGN` analysis.  A
#' report with no `BIGN`, or whose `BIGN` counts by no column variable of
#' the table, is a `warning` (`part` `"content"`, item
#' `"plan_col_header(header)"`): its header would print `N=NA`.
#'
#' Every `!r` value of the SPEC is read as R once; one that
#' does not read is an `error`, with the parser's message.  It is read, not
#' run, by the kind of slot it fills: an item's argument by the schema's
#' kind (a guard takes `condition ~ text`), the fields of R of the ARD and
#' of data.yml by their own (`where` one condition, `args` a call's
#' arguments, `derive` pieces `name = expression` and `post` steps between
#' `|`, `code` and `then` R code); those fields are R whether or not they
#' are written `!r`.  A report's value: `part` the report's key it is under
#' (`content`, `template`, `ard` ...), `item` its place
#' (`"content$plan_filter$args$where"`, `"ard$analyses$HR$code"`).  The
#' study's own (study.yml `setup`, defaults.yml, data.yml's populations,
#' records and datasets), on a check of every report only: `output_id` NA,
#' `part` `"study"`, `item` the file and the place
#' (`"data.yml: populations$SAF$where"`).  The ARD check's row and the
#' `program` warning for the same value are not given twice.  A report's
#' own program (a file, not a SPEC value) is checked by [tfl_check_code()].
#'
#' @param study A study read with [tfl_read_study_spec()], or its folder.
#' @param output_id The reports to check; `NULL` for every report.  An id
#'   the study has no report of is an error.
#' @param build `TRUE`: each report the checks above pass is also built
#'   -- its data read, its ARD made, its table,
#'   listing or figure object made and laid out as [tfl_run_output()]
#'   does, into a temporary RTF that is removed -- so that a report with no
#'   row can be made; one that cannot has an `error` row, `part`
#'   `"build"`.  A data row whose conditions (the template's and the
#'   report's, added together) leave no record is a `warning` row, item
#'   `"data.where"`, with the conditions and whose each is.  A few seconds a
#'   report.  `FALSE` (default): the checks above only.
#' @param tokens A named list of text, `list(OUTPUT_SECTION = "Demographics")`:
#'   tokens of every report's own layer, the same layer as its top-level
#'   `tokens:` (see [tfl_report()]).  A name in both a report's `tokens:` and
#'   `tokens =` is an `error` row of that report.
#' @param adam Where the data for the data check come from.  `TRUE`
#'   (default): the study's own datasets, from the paths of `spec/data.yml`
#'   (from the study folder), read as the study's program reads them and
#'   only when a check needs them; a dataset is read once.  `FALSE` (or `NULL`): no data check.  Or the ADaM
#'   data ([tfl_read_adam()]: a folder or a named list of data frames).  The check: a condition of the
#'   ARD definition (a `where` of the populations, records, analysis data or
#'   analyses) that holds `var != value` is looked at in the dataset it
#'   applies to: where `var` has NA there, the condition drops those rows (a
#'   filter keeps only TRUE), and a `warning` row (`part` `"ard"`) gives the
#'   count and the form that keeps them, `!var %in% value`.  No study
#'   folder, a dataset whose file is not there or is not listed, or a
#'   variable not in the dataset: no row.  The generated code is not changed.
#'   The same data check a table's header N (its `BIGN` analysis, from
#'   whatever data or population it names) against its counts: an analysis
#'   that groups by BIGN's variable and reads another dataset, whose data
#'   does not take the variable from the subjects (`add`), gives a `warning`
#'   row when the two data carry the variable and its value differs for a
#'   subject (the subject counted under one group in the N, another in the
#'   rows).  Only a table whose header shows the N (`{n}` in a column
#'   header that gives no values of its own) is looked at, and only the
#'   datasets of such tables are read.  And an analysis whose n is a count
#'   of subjects (`continuous`, `categorical`, `dichotomous`, `missing`,
#'   `mean_ci`, `proportion_ci`): after its data's steps that can be run
#'   here (the conditions, a `derive` of `NAME = expression`, `arrange`,
#'   `distinct`), a group of its by, strata or per where a subject has more
#'   than one record gives a `warning` row with the number of such groups,
#'   one of them, and what to check (the subject variable, the group
#'   variables, the data row's where, duplicates in the data).  Not for the
#'   methods that count records or events or each subject once themselves,
#'   data with no subject variable, or a step that cannot be run here
#'   (`then`, `code`, condition rows).  And a data row's `subjects_by`: a
#'   column of it that is not in the row's data or in the data
#'   of its `subjects_in`, where the columns are known here, is an `error`
#'   row naming the data row.
#'
#'   A key a file does not take (`study.yml`, a report file, `defaults.yml`,
#'   `options.yml`) is an `error` row of part
#'   `"file"`, its item the file and the key's path (`study.yml: settings:
#'   rouding`), its message what to write instead; the study is checked as
#'   read without it, and a report with one is not checked further.
#' @param standards The company's inputs the reports are checked with, as
#'   [tfl_ard_program()] takes them: a list with any of `ard_methods`,
#'   `ard_statistics`, `code_templates` (each a data frame or the path of its
#'   part file) and `settings`; one left out is tflspec's own (`list()`: all
#'   of them).  `NULL` (default): the study's copied standard, the part files
#'   of its series' copy (`spec/series/<series>/ard_methods.yml` ...).  Each
#'   part file is read against its keys: one that does not read is an
#'   `error` row of part `"file"` (`output_id` `NA`, `item` the file), and the
#'   reports are checked with tflspec's own for that part.  A report that
#'   needs a part the study's copy of its series does not have has a row of its
#'   own that names the file.  The
#'   `options.yml` of the study's series copies is checked against its keys
#'   too.  A report's analysis may name a method the standard's
#'   `ard_methods` defines.
#' @return A data frame, one row a problem: `output_id` (`NA` for the
#'   study's ARD definition as a whole and the study's own rows), `part`
#'   (`"file"`, `"study"`, `"ard"`, `"content"`, `"program"`, `"figure"`,
#'   `"codelists"`, `"build"`, `"data"`, `"analysis"`, `"template"`, `"report"`, `"page"`,
#'   `"names"`, or for a `!r` value the report's key it is under), `item` (the file, the
#'   analysis, the function and argument, the figure's part and
#'   field, or the code list's column), `level` (`"error"`, `"warning"`, `"note"`, `"check"`),
#'   `message` and `settled_by`: `"user"` for a row only the user can settle (the company's
#'   own `COMPANY` still the series' sample word, say), `""` for every row a
#'   rewritten report can settle.  Its attributes: `versions`, a data frame of the key
#'   packages (`package`, `installed`, `NA` when not installed); `ids`, the
#'   reports checked (the OK ones too); `kinds`, each report's kind, named
#'   by id; `outputs_dir`, the folder the report files are in, from the
#'   study folder.
#' @examples
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   # a study of the bundled ADSL, with one report
#'   d <- file.path(tempfile(), "study")
#'   dir.create(file.path(d, "adam"), recursive = TRUE)
#'   chr <- function(x) if (is.factor(x)) as.character(x) else x
#'   haven::write_xpt(as.data.frame(lapply(adsl, chr)), file.path(d, "adam", "adsl.xpt"))
#'   dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
#'   writeLines(c("spec_version: 3", "study_id: STUDY", "title: Example study",
#'              "settings:", "  output_path: output/tfl", "  program_dir: programs/tfl",
#'              "  file: '{output_id}.rtf'",
#'              "keys: {id: USUBJID}"), file.path(d, "study.yml"))
#'   writeLines(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.xpt}",
#'              "populations:", "  - id: SAF", "    dataset: ADSL",
#'              "    where: !r SAFFL == \"Y\""),
#'              file.path(d, "spec", "data.yml"))
#'   writeLines(c("rounding: sas", "tokens: {COMPANY: Sample Pharma, STATUS: DRAFT}"),
#'              file.path(d, "spec", "options.yml"))
#'   tfl_write_output(
#'     tfl_output("T-DM", "table",
#'                template = list(name = "tflspec_v1/t_summary", population = "SAF",
#'                                by = "TRT01A", continuous = "AGE")),
#'     file.path(d, "spec", "outputs", "T-DM.yml"))
#'   p <- tfl_check_spec(d)
#'   p
#'   tfl_check_reports(p)
#'   attr(p, "versions")
#' }
#' @seealso [tfl_check_reports()], [tfl_check_fix_text()], [tfl_ard_spec()],
#'   [tfl_schema_check()], [tfl_study_refs()]
#' @export
tfl_check_spec <- function(study, output_id = NULL, build = FALSE, adam = TRUE, tokens = NULL,
                           standards = NULL) {
  # (tfl_check_findings() asks for the study's own rows for the reports it is
  # given, once, and takes the rows with their rule and the reports read:
  # R/check_findings.R)
  study_wide <- .check_run$study_wide %||% is.null(output_id)
  # (the study's reports read once for the whole check, not again for each
  # report: R/outputs_once.R)
  if (.outputs_once_open()) on.exit(.outputs_once_close(), add = TRUE)
  tokens <- .tokens_arg(tokens, "tfl_check_spec()")
  if (!is.null(standards)) .rp_check_standards("tfl_check_spec()", standards)
  # (a key the study's files do not take: a row each, the study checked as
  # read without it -- R/spec_keys.R)
  key_rows <- .check_rows()
  if (is.character(study) && length(study) == 1L) {
    # (a folder with no study.yml reads as an empty study: said first, so
    # that the rows after it are not taken for the study's own)
    if (dir.exists(study) && !file.exists(.study_path("study", study))) {
      key_rows <- .check_rows(NA_character_, "study", "study.yml", "error", sprintf(
        "%s has no study.yml: is this the study folder? A study folder has study.yml and spec/.",
        study))
    }
    study <- tryCatch(tfl_read_study_spec(study), tflspec_spec_keys = function(e) {
      key_rows <<- rbind(key_rows, .spec_keys_check_rows(e$problems))
      e$spec
    })
  }
  if (!inherits(study, "tfl_study_spec")) {
    .ard_stop("tfl_check_spec(): `study` is a study read with tfl_read_study_spec(), or its folder.")
  }
  # the company's inputs (spec 9-1-1-7): `standards =` as tfl_ard_program()
  # takes it, the study's copied standard by default; its part files'
  # keys are checked, and the reports are checked with its ARD catalogs
  if (is.null(standards)) standards <- .study_standards(study$dir)
  std <- .check_standards_read(standards, study$dir)
  old_cat <- .set_catalogs(std$standards$ard_statistics, std$standards$ard_methods)
  on.exit(options(old_cat), add = TRUE)
  # (the reports' ARD code written with these catalogs, not the study's copy
  # again: with `standards =` given, or a part that did not read, the core
  # series' part)
  ck_cat <- list(statistics = std$standards$ard_statistics %||% .series_part("statistics"),
                 methods = std$standards$ard_methods %||% .series_part("methods"))
  rows <- list(.check_rows(), key_rows, std$rows)
  if (study_wide) rows[[length(rows) + 1L]] <- .spec_key_type_study_rows(study$dir)
  # (maps its readers do not close: a row each key, R/spec_keys.R .closed_maps())
  if (study_wide) rows[[length(rows) + 1L]] <- .closed_maps_study_rows(study$dir)
  add <- function(...) rows[[length(rows) + 1L]] <<- .check_rows(...)
  one <- function(x) .ai_one_line(conditionMessage(x))

  # the report files, each on its own: one that cannot be read is an error
  # of that report (its file's name), and stops no other
  outs <- list()
  bad <- character()
  out_dir <- if (!is.null(study$dir)) .outputs_dir(study$dir)
  if (!is.null(out_dir) && dir.exists(out_dir)) {
    for (f in list.files(out_dir, "\\.ya?ml$", recursive = TRUE, full.names = TRUE)) {
      fr <- .check_file_read(f)
      r <- fr$output
      # (a value that is not of its key's type: a row, R/spec_key_types.R)
      rows[[length(rows) + 1L]] <- fr$type_rows
      if (inherits(r, "error")) {
        id <- sub("\\.ya?ml$", "", basename(f))
        bad <- c(bad, id)
        # (keys it does not take: a row a key, R/spec_keys.R)
        if (inherits(r, "tflspec_spec_keys")) {
          rows[[length(rows) + 1L]] <- .spec_keys_check_rows(r$problems, id)
        } else if (inherits(r, "tflspec_old_form") && r$form %in% c("figure_data_map", "listing_data_map")) {
          # (a figure's or a listing's old data map: one error on its `data`,
          # spec 1-12-7-2 SR1339, #1268)
          add(output_id = id, part = "data", item = "data", level = "error", message = .data_map_check_text)
        } else if (inherits(r, "tflspec_no_template")) {
          # (no template: the report's row, every report names one)
          add(output_id = id, part = "template", item = "template", level = "error", message = one(r))
        } else {
          add(output_id = id, part = "file", item = basename(f), level = "error",
              message = paste("the YAML cannot be read as a report file:", one(r)))
        }
        next
      }
      if (inherits(r, "tfl_output")) r <- list(r)
      # (a table's `data:` written as a map: the check's error, spec
      # 1-12-7-2 SR1339 -- its reader keeps it until #1394 moves it)
      if (fr$data_is_map) {
        add(output_id = sub("\\.ya?ml$", "", basename(f)), part = "data", item = "data",
            level = "error", message = .data_map_check_text)
      }
      for (o in r) {
        outs[[o$id]] <- o
        # (a report file is `<id>.yml`, spec 5-1-4-1; every report has a
        # label, 5-1-5-1-1: rows here, the read does not stop on them, so a
        # draft still reads)
        stem <- sub("[.]ya?ml$", "", basename(f))
        if (!identical(stem, as.character(o$id))) {
          add(output_id = o$id, part = "file", item = basename(f), level = "error",
              message = sprintf(paste0("the file is %s and its `id:` is %s: a report file is named ",
                                       "<id>.yml; rename the file or change its id."),
                                basename(f), o$id))
        }
        lab <- unlist(o$label)
        if (!length(lab) || all(is.na(lab) | !nzchar(trimws(as.character(lab))))) {
          add(output_id = o$id, part = "report", item = "label", level = "error",
              message = .no_label_text)
        }
      }
    }
  }
  # (reports the caller holds, not saved: in place of the files' of their ids)
  ov <- .outputs_once$override
  if (length(ov)) {
    outs[names(ov)] <- ov
    bad <- setdiff(bad, names(ov))
  }
  # (the study's series copies' R/ files: a wrong file is a row, its functions' siblings stay known, #1618)
  rows[[length(rows) + 1L]] <- .series_fn_check_rows(study$dir)
  ids <- output_id %||% c(names(outs), bad)
  miss <- setdiff(ids, c(names(outs), bad))
  if (length(miss)) {
    .ard_stop(sprintf("tfl_check_spec(): no report %s in the study.",
                      paste(sQuote(miss), collapse = ", ")))
  }
  kinds <- vapply(outs, function(o) o$kind %||% "table", "")
  # (the study's datasets: no object of a report takes one's name)
  study_ds <- .obj_study_datasets(study)
  # the study's code lists the reports name: a list or a code the study has
  # not got is an error (R/check_spec_study_refs.R); a report whose own code
  # lists name one cannot be resolved, and its other checks would stop on it
  refs <- tfl_check_study_refs(study, outs[setdiff(ids, bad)])
  unresolved <- attr(refs, "unresolved")
  rows[[length(rows) + 1L]] <- cbind(refs[c("output_id", "part", "item", "level", "message")],
                                           rule = rep(NA_character_, nrow(refs)))
  # a report's own list's colours, shapes and line types (the study's lists':
  # the problems of their read, below)
  refd <- .check_codelist_display_rows(outs[setdiff(ids, bad)])
  if (NROW(refd)) rows[[length(rows) + 1L]] <- refd
  # (the reports whose header shows BIGN's N, .bign_shown())
  n_shown <- character()

  # what the user wrote and a study's R fields hold: a test for a blank text,
  # where study$adam has NA (a template's own rows are not the user's: left out)
  blank_note <- function(output_id, msg) {
    at <- regmatches(msg, regexec("^(.*?) / ([^:]+): (.*)$", msg, perl = TRUE))[[1L]]
    add(output_id = output_id, part = "ard", item = paste(at[2L], "/", at[3L]), level = "note",
        message = at[4L])
  }
  # the study's own `!r` values that do not read (study.yml, defaults.yml,
  # data.yml), on a full check only (R/check_spec_r_parse.R)
  wks <- .check_rows()
  if (study_wide) {
    rows[[length(rows) + 1L]] <- wks <- .r_walk_study(study)
    rows[[length(rows) + 1L]] <- .check_dataset_then(study)
    dd <- study$data %||% list()
    for (m in c(.blank_entry_notes(dd$populations, c("where", "derive")),
                .blank_entry_notes(dd$records, "where"),
                .blank_entry_notes(dd$datasets, "then", function(e) as.character(e$dataset %||% NA)[1L]))) {
      blank_note(NA_character_, m)
    }
    # what the study's lists have that their read let through (the study
    # still opens): a code twice, a code that is a number in the YAML
    sp <- attr(study$codelists, "problems")
    for (i in seq_len(NROW(sp))) {
      src <- if (!is.null(sp$source) && !identical(sp$source[i], "study")) paste0(" (", sp$source[i], ")") else ""
      add(output_id = NA_character_, part = "study",
          item = paste0("codelists: ", if (is.na(sp$list[i])) "" else sp$list[i], src),
          level = sp$level[i], message = sp$message[i])
    }
    # a file name pattern (the study's `settings: file` / `program`, a TOC
    # entry's own `file` / `program`) with a `{...}` that is not one of its fields:
    # the name would be written as it stands for every report
    # (a `settings:`, `toc:` or entry written as a text or a list is not read here:
    # its own row of the file check says what it should be, 0008)
    stg <- if (is.list(study$study) && is.list(study$study$settings)) study$study$settings else list()
    pats <- list(list(NA_character_, stg$file, "settings: file"),
                 list(NA_character_, stg$program, "settings: program"))
    toc_outs <- if (is.list(study$toc) && is.list(study$toc$outputs)) study$toc$outputs else list()
    for (e in toc_outs) {
      if (!is.list(e)) next
      for (k in c("file", "program")) pats[[length(pats) + 1L]] <- list(e$id %||% NA_character_, e[[k]], paste0("toc: ", k))
    }
    for (pt in pats) {
      msg <- .file_name_unknown(pt[[2L]])
      if (!is.null(msg)) add(output_id = pt[[1L]], part = "study", item = pt[[3L]], level = "error", message = msg)
    }
    # a study code list named like an ADaM column adam_meta does not map:
    # study$adam has no levels of it (the name is not a mapping).  It reads the
    # datasets' columns: not with `adam = FALSE`, which reads no data
    for (w in if (is.null(adam) || isFALSE(adam)) list() else .study_list_unmapped(study)) {
      add(output_id = NA_character_, part = "study", item = paste0("codelists: ", w$list),
          level = "warning", message = w$message)
    }
  }
  # a report's own code list with a code the define's list of its column
  # does not have (the column adam_meta maps; codes, not labels)
  rows[[length(rows) + 1L]] <- .check_define_code_rows(study, outs[setdiff(ids, bad)])
  # (each report's checks with its own template's series' functions,
  # tflspec#1096: set for each report's step, the study's back after)
  sf_was <- .series_fns_scope()
  on.exit(.series_fns_scope(sf_was), add = TRUE)
  .not_checked_open()
  on.exit(.not_checked_close(), add = TRUE)
  not_checked <- function(prev) {
    for (m in .not_checked_take()) {
      add(output_id = prev, part = "ard", item = "functions", level = "note", message = m)
    }
  }
  prev <- NA_character_
  for (id in setdiff(ids, bad)) {
    if (!is.na(prev)) not_checked(prev)
    prev <- id
    o <- outs[[id]]
    .series_fns_scope(.series_fns_for(o, .series_study_dir(study)))
    for (m in c(.blank_entry_notes(o$ard$analysis_data, c("where", "derive", "code", "then")),
                .blank_entry_notes(o$ard$analyses, c("where", "post", "code")))) {
      blank_note(id, m)
    }
    if (id %in% unresolved) next
    # an entry of its lists that is not a map: one error row, the report's
    # other checks would stop on R's `$` error (R/object_list.R, #1000)
    sh <- .check_entry_rows(o, id)
    if (nrow(sh)) {
      rows[[length(rows) + 1L]] <- sh
      next
    }
    rows[[length(rows) + 1L]] <- wk <- .check_r_parse_rows(o, id)  # an `!r` value that is not R
    # its template's definition: a param with no type, a chain deeper than 6 (R/tpl_chain.R)
    # (a check that stops is an error row of the report)
    rows[[length(rows) + 1L]] <- tryCatch(.tpl_chain_check_rows(o, study, id, outs), error = function(e) {
      .check_rows(output_id = id, part = "template", item = "template", level = "error",
                  message = paste0("its template's definition does not read: ", conditionMessage(e)))
    })
    # its ARD definition, written as its program: the definition's problems
    # are errors; what the installed packages do not know, notes; a program
    # that cannot be written otherwise, a warning
    if (!is.null(study$dir) && length(o$ard$analyses)) {
      own_fns <- list()
      withCallingHandlers(
        tryCatch(tfl_ard_code(study, output_id = id, save = FALSE,
                              statistics = ck_cat$statistics, methods = ck_cat$methods), error = function(e) {
          p <- e$problems
          if (is.data.frame(p) && nrow(p)) {
            # (a field of R that does not read: the walker's row says it)
            p <- .r_ard_problems_left(p, rbind(wk, wks))
            if (nrow(p)) {
              # (a problem frame may lack a column: the report's id, no row)
              col <- function(k) {
                if (is.null(p[[k]])) rep(NA_character_, nrow(p)) else as.character(p[[k]])
              }
              oid <- col("output_id")
              prow <- col("row")
              fld <- col("field")
              add(output_id = ifelse(is.na(oid), id, oid), part = "ard",
                  item = ifelse(!is.na(prow) & nzchar(prow), paste0(prow, "$", fld), fld),
                  level = "error", message = p$message)
            }
          } else if (!any(wk$level == "error" & wk$part == "ard")) {
            # (not when an `analysis:` value that does not read is the cause: the
            # walker's row says it)
            add(output_id = id, part = "program", item = "ard", level = "warning",
                message = paste("the ARD program cannot be written:", one(e)))
          }
          NULL
        }),
        warning = function(w) {
          # (an argument the installed cards / cardx function does not have, or
          # of the wrong kind, SR0259, K21: a warning -- the program stops, or
          # the name goes through `...` and a wrong number is made quietly;
          # the other findings of the read are notes)
          lv <- if (inherits(w, "tflspec_ard_arg_warning")) "warning" else "note"
          for (m in strsplit(conditionMessage(w), "\n  ", fixed = TRUE)[[1L]]) {
            at <- regmatches(m, regexec("^([^ ]+) / ([^:]+): ", m))[[1L]]
            add(output_id = if (length(at)) at[2L] else id, part = "ard",
                item = if (length(at)) at[3L] else "", level = lv,
                message = if (length(at)) substring(m, nchar(at[1L]) + 1L) else m)
          }
          invokeRestart("muffleWarning")
        },
        # (information of the read, .tfl_ard_spec(): a note of the report)
        tflspec_ard_note = function(m) {
          add(output_id = id, part = "ard", item = "", level = "note",
              message = sub("\n$", "", conditionMessage(m)))
          invokeRestart("muffleMessage")
        },
        tflspec_ard_own_methods = function(m) {
          own_fns[[length(own_fns) + 1L]] <<- m
        })
      # (an own function defined nowhere: a mistyped method, R/check_spec_own_fn.R)
      rows[[length(rows) + 1L]] <- .check_own_fn_rows(own_fns, o, id, study)
    }
    # (a rounding argument is an error of the report, SR0359)
    ro <- tryCatch(withCallingHandlers(tfl_resolve_output(o, study, tokens = tokens),
      # (an argument's text with a backslash before a quote, inside the template's quotes:
      # printed as written now, a note)
      tfl_hand_escape = function(m) {
        add(output_id = id, part = "template", item = paste0("template$args$", m$arg), level = "note",
            message = conditionMessage(m))
      }), error = function(e) e)
    if (inherits(ro, "error")) {
      # (a kind its template does not make: the chain's row said it, once)
      if (inherits(ro, "tflspec_kind_mismatch")) next
      add(output_id = id, part = "content", item = if (inherits(ro, "tflspec_rounding_arg")) ro$item else "",
          level = "error", message = one(ro))
      next
    }
    # (a package its program needs and this PC lacks, R/needs_package.R)
    rows[[length(rows) + 1L]] <- .needs_check_rows(ro, id)
    # (a token its page says that has no value: the code cannot be written)
    miss <- .page_missing_tokens(ro$page %||% list(), ro$tokens, .report_page_value_cols(ro))
    if (nrow(miss)) {
      add(output_id = id, part = "page", item = paste0(miss$band, " ", miss$line, ": {", miss$token, "}"),
          level = "error", message = .page_missing_text(miss))
    }
    # (COMPANY still the series' sample value, printed: SR1369, K29)
    sm <- .page_sample_token_rows(ro, study, id)
    if (nrow(sm)) rows[[length(rows) + 1L]] <- sm
    # (a header that shows BIGN's N: the N check looks at that N only)
    if (.bign_shown(ro)) n_shown <- c(n_shown, id)
    # its own titles under a study header that prints the label, the title
    # and the population from the report's keys: printed twice (#518)
    if (length(.page_args(o$page$titles))) {
      # (the report resolved above: its style is found)
      cfg <- .report_fold_style(o, study)$set
      tok <- .page_output_tokens_used(.page_config_flat(cfg))
      if (length(tok)) {
        add(output_id = id, part = "page", item = "titles", level = "warning",
            message = sprintf(paste0("the study's header prints the report's label, title and population ",
                                     "already (%s): `page: titles` prints them twice. Remove `page: titles`; ",
                                     "`label:` and the analysis set (the subjects data row's `population:`, or the ",
                                     "template's `population`) fill the header."),
                              paste0("{", tok, "}", collapse = ", ")))
      }
    }
    # what the AI marked to confirm (`ai: confirm`): to look at
    cf <- .ai_confirm_rows(ro)
    if (nrow(cf)) {
      add(output_id = id, part = "content", item = ifelse(is.na(cf$item), cf$where, paste0(cf$where, "$", cf$item)),
          level = "check", message = paste0("to confirm: ", cf$why))
    }
    # the report as written: what stops the build far from its cause
    rows[[length(rows) + 1L]] <- .check_static_rows(o, id, study)
    # its analysis set against the study: data.yml's sets, the TOC's line
    rows[[length(rows) + 1L]] <- .check_set_rows(o, id, study, ro)
    # an own figure's records row kept to the subjects, said as a note (R/check_subjects_note.R)
    rows[[length(rows) + 1L]] <- .check_subjects_note_rows(o, id, ro)
    # a records row that reads every subject beside a set not named adsl_sub (SR1556)
    rows[[length(rows) + 1L]] <- .check_reads_all_rows(o, id, ro)
    # the header's text of the set against the data's (R/check_spec_set_text.R)
    rows[[length(rows) + 1L]] <- .check_set_text_rows(o, id, study, ro)
    # the names its fields give: a figure's that nothing above makes, a
    # table's named block (R/object_list.R)
    rows[[length(rows) + 1L]] <- .check_object_rows(ro, id, study_ds)
    # digits by a value of a variable the ARD does not group its rows by
    rows[[length(rows) + 1L]] <- .check_digit_key_rows(ro, id)
    # plan_cells() keys that name nothing, and so make no cells (R/check_spec_static.R)
    rows[[length(rows) + 1L]] <- .check_cell_key_rows(ro, id)
    # a denominator its calls split by a column besides the groups (K27)
    rows[[length(rows) + 1L]] <- .check_den_split_rows(ro, id)
    # a column header's N with no BIGN to take it from (R/check_spec_header_n.R)
    # (a template report's N is its template's: no row)
    rows[[length(rows) + 1L]] <- .check_header_n_rows(ro, id, template = .tpl_spec_of(o)$name)
    # a table's widths and cells as resolved, where the build would stop
    # (R/check_spec_layout.R)
    rows[[length(rows) + 1L]] <- .check_layout_rows(ro, id)
    if (inherits(ro$content, "tfl_r")) next
    # a figure drawn by a content function's card (`- km_curves: {...}`,
    # .fig_content_table()): its program is written
    fig_card <- if (identical(ro$kind, "figure")) tryCatch(.fig_content_card(ro), error = function(e) e)
    if (!is.null(fig_card)) {
      r <- tryCatch(suppressMessages(suppressWarnings(tfl_content_code(ro))), error = function(e) e)
      if (inherits(r, "error")) {
        add(output_id = id, part = "figure", item = "figure", level = "error", message = one(r))
      }
      next
    }
    # a figure designer's design (its layers as the content): an old form
    if (identical(ro$kind, "figure") && !.fig_new_content(ro$content)) {
      if (length(ro$content)) {
        add(output_id = id, part = "figure", item = "content", level = "error",
            message = .old_form_text("fig_design"))
      }
      next
    }
    form_ok <- TRUE
    # (the cells plan_stat_groups() names -- a column's heading, "n (%)" --
    # are plan_cells() entries of their own, no row's label)
    groups <- as.character(unlist(lapply(
      Filter(function(it) identical(it$fn, "plan_stat_groups"), ro$content),
      function(it) names(it$args))))
    groups <- groups[nzchar(groups) & !startsWith(groups, ".")]
    # (a reference to the study's code lists, `!r study$codelists$SEX` -- a
    # template's default, t_dm_baseline's value_labels -- is checked as its
    # value, the study's list, as the program's setup and tfl_content_run()
    # have it: R the check would refuse in a slot of texts)
    # (the schema's names once for the report, not for each card)
    schema_names <- names(tfl_schema())
    for (it in .content_to_check(ro)) {
      p <- tfl_schema_check(it)
      if (nrow(p) && identical(it$fn, "plan_cells") && length(groups)) {
        p <- p[!(p$arg %in% groups & grepl("is a row's label", p$message, fixed = TRUE)), , drop = FALSE]
      }
      if (nrow(p)) {
        # (an argument the function does not have stops the program: an
        # error; the schema's other warnings -- a renamed argument -- are
        # notes, the code is written)
        lv <- ifelse(p$level == "error" | grepl("has no argument", p$message, fixed = TRUE),
                     "error", "note")
        add(output_id = id, part = "content",
            item = ifelse(nzchar(p$arg), paste0(p$fn, "(", p$arg, ")"), p$fn),
            level = lv, message = p$message)
        if (any(lv == "error")) form_ok <- FALSE
      }
      # (a function of the schema its installed package does not have yet:
      # the program would stop.  The package is the schema's, rtfreporter
      # when it names none -- a figure's layer is ggplot2's or ggsurvfit's.
      # The schema's `tflspec` functions, theme_tfl() and scale_*_tfl(), are
      # the study's figure setup's, no package's: not looked up)
      fn <- it$fn %||% ""
      pkg <- if (fn %in% schema_names) tfl_schema(fn)$package %||% "rtfreporter" else ""
      if (!grepl("::", fn, fixed = TRUE) && nzchar(pkg) && !identical(pkg, "tflspec") &&
          !nrow(p[p$level == "error", , drop = FALSE])) {
        m <- .pkg_fn_missing(paste0(pkg, "::", fn))
        if (!is.null(m)) add(output_id = id, part = "program", item = fn, level = "warning",
                             message = paste0(m, ": update ", pkg))
      }
    }
    # the report's code, written: a stop is a warning (the form is right,
    # the code is not); not when an `!r` that does not read is already
    # an error (the walker's row says it, R/check_spec_r_parse.R)
    if (form_ok && !any(wk$level == "error")) {
      r <- tryCatch(suppressMessages(suppressWarnings(tfl_content_code(ro))), error = function(e) e)
      if (inherits(r, "error")) {
        add(output_id = id, part = "program", item = "content", level = "warning",
            message = paste("the report's code cannot be written:", one(r)))
      }
    }
  }
  .series_fns_scope(sf_was)
  if (!is.na(prev)) not_checked(prev)
  # (what the checks after this read, a condition of a function not known here: the study's note)
  # (with the study's data, each dataset read once for the data checks: a
  # `!=` that drops the rows where the variable is NA)
  # (the data checks' ARD definition: of these reports, built once)
  .check_ard$ids <- setdiff(ids, bad)
  .check_run$fields <- list()
  .check_ard$value <- NULL
  on.exit({ .check_ard$ids <- NULL; .check_ard$value <- NULL }, add = TRUE)
  get_df <- if (!is.null(adam) && !isFALSE(adam) && !is.null(study$dir)) .ne_na_reader(study, adam)
  .nc_open()
  on.exit(.nc_close(), add = TRUE)
  rows[[length(rows) + 1L]] <- .nc_check("ne_na", function(.ids) .check_ne_na_rows(study, adam, .ids, study_wide,
                                                 get_df = get_df), setdiff(ids, bad))
  # (and a table's header N and its counts: a column variable of two data that
  # differs for a subject, R/check_spec_n.R)
  rows[[length(rows) + 1L]] <- .nc_check("n", function(.ids) .check_n_rows(study, adam, .ids,
                                             get_df = get_df), intersect(setdiff(ids, bad), n_shown))
  # (and an n of subjects that counts a subject more than once in a group,
  # R/check_spec_n_subjects.R)
  rows[[length(rows) + 1L]] <- .nc_check("n_subjects", function(.ids) .check_n_subject_rows(study, adam, .ids, get_df = get_df), setdiff(ids, bad))
  # (and a nested variable that has a value outside the parent's level, R/check_spec_nest.R)
  rows[[length(rows) + 1L]] <- .nc_check("nest", function(.ids) .check_nest_rows(study, adam, .ids, get_df = get_df), setdiff(ids, bad))
  # (and a data row's subjects_by, a column of both data, R/check_spec_subjects_by.R)
  rows[[length(rows) + 1L]] <- .nc_check("subjects_by", function(.ids) .check_subjects_by_rows(study, adam, .ids, get_df = get_df), setdiff(ids, bad))
  # (and a level of the worst-level column that worst_levels lacks, R/check_spec_worst.R)
  rows[[length(rows) + 1L]] <- .nc_check("worst", function(.ids) .check_worst_rows(study, adam, .ids, get_df = get_df), setdiff(ids, bad))
  # (and the groups and the other factors of adjusted means, R/check_spec_lsmeans.R)
  rows[[length(rows) + 1L]] <- .nc_check("lsmeans", function(.ids) .check_lsmeans_rows(study, adam, .ids, get_df = get_df), setdiff(ids, bad))
  # (and a group of the by variable the template leaves out of the output when it has no record, R/check_spec_group_gone.R)
  rows[[length(rows) + 1L]] <- .nc_check("group_gone", function(.ids) .check_group_gone_rows(study, adam, .ids, outs, get_df = get_df), setdiff(ids, bad))
  # (and a nested count's records with no value of one of its variables, R/check_spec_no_term.R)
  rows[[length(rows) + 1L]] <- .nc_check("no_term", function(.ids) .check_no_term_rows(study, adam, .ids, get_df = get_df), setdiff(ids, bad))
  # (and a test of independent groups on a subject's own groups, R/check_spec_apart.R)
  rows[[length(rows) + 1L]] <- .nc_check("apart", function(.ids) .check_apart_rows(study, adam, .ids, get_df = get_df), setdiff(ids, bad))
  # (and a column whose numeric partner is not one to one with it, which
  # order_levels() then leaves in today's order, R/check_spec_partner.R)
  rows[[length(rows) + 1L]] <- .nc_check("partner", function(.ids) .check_partner_rows(study, adam, .ids, get_df = get_df), setdiff(ids, bad))
  # (and a column variable's group in the data that the report's list of groups lacks,
  # R/check_spec_groups.R, SR1388)
  rows[[length(rows) + 1L]] <- .nc_check("groups", function(.ids) .check_groups_rows(study, adam, .ids, outs, get_df = get_df), setdiff(ids, bad))
  # (and a code of PARAMCD that PARAM's text cannot stand for, R/text_partner.R, SR1549)
  rows[[length(rows) + 1L]] <- .nc_check("param_text", function(.ids) .check_param_text_rows(study, adam, .ids, outs, get_df = get_df), setdiff(ids, bad))
  # (and the datasets and columns an analysis names, R/check_spec_columns.R)
  rows[[length(rows) + 1L]] <- .nc_check("columns", function(.ids) .check_columns_rows(study, adam, .ids, get_df = get_df,
                                                   said = do.call(rbind, rows)$message), setdiff(ids, bad))
  # (and a variable with no code list: its order and its empty levels, R/check_spec_no_codelist.R)
  rows[[length(rows) + 1L]] <- .nc_check("no_codelist", function(.ids) .check_no_codelist_rows(study, adam, .ids, outs, get_df = get_df), setdiff(ids, bad))
  # (and a condition's value that neither the data nor the code list has, R/check_spec_where_values.R)
  rows[[length(rows) + 1L]] <- .nc_check("where_values", function(.ids) .check_where_values_rows(study, adam, .ids, outs, get_df = get_df), setdiff(ids, bad))
  # (and a condition's variable the data lack, a blank asked for where the data have none, R/check_spec_where_columns.R)
  rows[[length(rows) + 1L]] <- .nc_check("where_columns", function(.ids) .check_where_columns_rows(study, adam, .ids, outs, get_df = get_df), setdiff(ids, bad))
  # (and a template's default condition a report's own value replaces and no longer reads, R/check_spec_where_dropped.R)
  rows[[length(rows) + 1L]] <- .nc_check("where_dropped", function(.ids) .check_where_dropped_rows(study, .ids, outs), setdiff(ids, bad))
  # (the functions a report's condition names that are not known here, the study's note)
  not_checked(NA_character_)
  .not_checked_close()
  # (and what the checks could not work out, one row a report, R/check_spec_not_checked.R)
  rows[[length(rows) + 1L]] <- .nc_rows(ids = ids, rows = do.call(rbind, rows))
  out <- do.call(rbind, rows)
  # (a plan_cells() key the schema's check has said is a row's label: that line says more, the key's
  # own check (R/check_spec_static.R) is left out)
  lab <- grepl("is a row's label", out$message, fixed = TRUE)
  if (any(lab)) {
    key_of <- function(m, rx) ifelse(grepl(rx, m), sub(paste0(".*", rx, ".*"), "\\1", m), NA_character_)
    said <- paste(out$output_id[lab], key_of(out$message[lab], "plan_cells: `([^`]*)` is a row's label"))
    dup <- grepl("^plan_cells[(][)] names `", out$message) &
      paste(out$output_id, key_of(out$message, "^plan_cells[(][)] names `([^`]*)`")) %in% said
    out <- out[!dup, , drop = FALSE]
  }
  out <- out[is.na(out$output_id) | out$output_id %in% ids, , drop = FALSE]
  if (isTRUE(build) && !is.null(study$dir)) {
    # the reports the checks pass: built, so that no row means it can be made
    clean <- setdiff(ids, c(bad, out$output_id[out$level == "error"]))
    if (length(clean)) out <- rbind(out, .check_build_rows(outs[clean], study))
  }
  rownames(out) <- NULL
  # (the rows only the user can settle are marked, R/check_spec_rules.R)
  out <- .check_settled_by(out)
  attr(out, "versions") <- .check_versions()
  attr(out, "ids") <- ids
  attr(out, "kinds") <- kinds[intersect(ids, names(kinds))]
  # (the rows' own rule, a K-number the check knows, and the reports as read
  # are tfl_check_findings()'s, not the result's)
  .check_run$last <- list(rows = out, reports = outs[intersect(ids, names(outs))])
  out$rule <- NULL
  attr(out, "outputs_dir") <- if (!is.null(study$dir) && !is.null(out_dir)) {
    .check_rel_path(out_dir, study$dir)
  } else NA_character_
  out
}

# The ARD definition the data checks read: of the reports the run checks (and
# the study's own rows), built once for the run -- not once for each data
# check, and not of every report of the study.  Outside a run, the study's
# whole as before.  An error is raised for each caller to take as it did.
.check_ard <- new.env(parent = emptyenv())
.check_ard$ids <- NULL
.check_ard$value <- NULL
.check_ard_spec <- function(study) {
  if (is.null(.check_ard$ids)) return(.ard_spec_of_study(study, any_record = FALSE)$spec)
  if (is.null(.check_ard$value)) {
    .check_ard$value <- list(v = tryCatch(
      .ard_spec_of_study(study, output_id = .check_ard$ids, any_record = FALSE)$spec,
      error = function(e) e))
  }
  v <- .check_ard$value$v
  if (inherits(v, "error")) stop(v)
  v
}

# One report file as the check takes it: the report read (or the error), the
# rows of its keys' types, and whether its `data:` is written as a map.  In a
# pass over reports one at a time (tfl_check_findings()) a file whose text is
# the same is not read again.
.check_file_read <- function(f) {
  one <- function() {
    list(output = tryCatch(tfl_read_output(f), error = function(e) e),
         type_rows = .spec_key_type_rows(f, "report", sub("\\.ya?ml$", "", basename(f))),
         data_is_map = .file_data_is_map(f))
  }
  if (!isTRUE(.yaml_kept$on)) return(one())
  key <- paste("file", f, rlang::hash(paste(.read_utf8(f), collapse = "\n")), .yaml_kept$opts)
  v <- .yaml_kept$values[[key]]
  if (!is.null(v)) return(v[[1L]])
  v <- one()
  if (length(.yaml_kept$values) > 3000L) .yaml_kept$values <- list()
  .yaml_kept$values[[key]] <- list(v)
  v
}

# A path from the study folder (as written, forward slashes), when under it
.check_rel_path <- function(path, dir) {
  p <- normalizePath(path, winslash = "/", mustWork = FALSE)
  d <- paste0(normalizePath(dir, winslash = "/", mustWork = FALSE), "/")
  if (startsWith(p, d)) substring(p, nchar(d) + 1L) else p
}

# One error row a report that cannot be made: its content or its RTF (in
# the study folder, with the study's rounding, as tfl_run_output() makes it)
.check_build_rows <- function(outs, study) {
  # (the study's reports read once for the pass, not again in each report's
  # ARD build: R/outputs_once.R)
  if (.outputs_once_open()) on.exit(.outputs_once_close(), add = TRUE)
  old <- setwd(study$dir)
  on.exit(setwd(old), add = TRUE)
  old_r <- .study_rounding_option(study)
  on.exit(options(old_r), add = TRUE)
  rows <- list(.check_rows())
  # (each report made with its own template's series' functions)
  sf_was <- .series_fns_scope()
  on.exit(.series_fns_scope(sf_was), add = TRUE)
  for (id in names(outs)) {
    .series_fns_scope(.series_fns_for(outs[[id]], .series_study_dir(study)))
    built <- NULL
    # the content made and its RTF written, as tfl_run_output() does (a
    # table's plan items run only when it is laid out), in a folder of its
    # own that is removed with whatever the writing left beside it
    tmp <- tempfile("check-build")
    notes <- new.env()
    none <- character()
    e <- tryCatch({
      # (a data row whose conditions, the template's and the report's, leave no record:
      # the program says so in a message; the check shows it as a warning)
      built <- withCallingHandlers(
        .output_build_content(outs[[id]], study),
        message = function(m) {
          if (grepl("no record meets all the conditions", conditionMessage(m), fixed = TRUE)) {
            none <<- c(none, trimws(conditionMessage(m)))
          }
        })
      tryCatch(.output_write_rtf(outs[[id]], built, study, file.path(tmp, paste0(id, ".rtf")),
                                 notes = notes),
               error = function(e) .ard_stop(paste0("the RTF: ", conditionMessage(e))))
      NULL
    }, error = function(e) e, finally = unlink(tmp, recursive = TRUE))
    if (!is.null(e)) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = id, part = "build", item = "", level = "error",
        message = paste("the report cannot be made:", .ai_one_line(conditionMessage(e))))
      next
    }
    for (m in unique(none)) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = id, part = "build", item = "data.where", level = "warning", message = .ai_one_line(m))
    }
    # a cell template of the report's own that its rows never reach
    if (!is.null(notes$msgs)) {
      rows[[length(rows) + 1L]] <- .check_unreached_rows(id, notes$msgs, built, outs[[id]]$content,
                                                         .cell_templates_before(outs[[id]], study))
    }
    # a table, listing or figure made, not placed (`page: layout:`) and not
    # used by another object: a note, not a stop (canon 11-28); a helper
    # object (a data frame) says nothing
    for (nm in .layout_unplaced(outs[[id]], built)) {
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = id, part = "build", item = "page.layout", level = "note",
        message = sprintf(paste0("the content makes %s (%s), which the page layout does not place ",
                                 "and no other object reads: place it (`- {object: %s}`) or ",
                                 "leave it out."), nm, .what(built[[nm]]), nm))
    }
  }
  do.call(rbind, rows)
}

#' The check's three levels, a report at a time
#'
#' [tfl_check_spec()]'s rows summed up by report: its level -- `ERROR`
#' (it cannot be copied into the study), `WARNING` (its program cannot be
#' written), `OK` (its code is written) -- with the counts behind it, and
#' apart from the level, what the AI marked to confirm (`tflplanner::tfl_ai_confirm()`).
#' A problem of the study's ARD definition as a whole (no report) counts
#' for every report.
#'
#' @param problems [tfl_check_spec()]'s result.
#' @return A data frame, one row a report: `output_id`, `level`
#'   (`"ERROR"`, `"WARNING"`, `"OK"`), `errors`, `warnings`, `notes`
#'   (the counts), `confirms` (how many marked to confirm), `confirm`
#'   (their texts, `; ` between them; `NA` for none) and `user` (how many
#'   of the error and warning rows only the user can settle, the
#'   `settled_by` column of `problems`; 0 when it has none).
#' @seealso [tfl_check_spec()], [tfl_check_fix_text()]
#' @keywords internal
#' @export
tfl_check_reports <- function(problems) {
  ids <- attr(problems, "ids") %||% unique(stats::na.omit(problems$output_id))
  if (!length(ids)) {
    return(data.frame(output_id = character(), level = character(), errors = integer(),
                      warnings = integer(), notes = integer(), confirms = integer(),
                      confirm = character(), user = integer(), stringsAsFactors = FALSE))
  }
  n <- function(id, lv) sum(problems$level == lv & (is.na(problems$output_id) | problems$output_id == id))
  errors <- vapply(ids, n, 1L, lv = "error")
  warnings <- vapply(ids, n, 1L, lv = "warning")
  notes <- vapply(ids, n, 1L, lv = "note")
  confirm <- vapply(ids, function(id) {
    m <- problems$message[problems$level == "check" & problems$output_id %in% id]
    if (length(m)) paste(sub("^to confirm: ", "", m), collapse = "; ") else NA_character_
  }, "")
  data.frame(output_id = ids,
             level = ifelse(errors > 0L, "ERROR", ifelse(warnings > 0L, "WARNING", "OK")),
             errors = unname(errors), warnings = unname(warnings), notes = unname(notes),
             confirms = vapply(ids, n, 1L, lv = "check"), confirm = unname(confirm),
             user = vapply(ids, function(id) {
               s <- problems$settled_by
               if (is.null(s)) return(0L)
               sum(s %in% "user" & problems$level %in% c("error", "warning") &
                     (is.na(problems$output_id) | problems$output_id == id))
             }, 1L),
             stringsAsFactors = FALSE, row.names = NULL)
}

#' The text that asks the agent to fix a draft
#'
#' For each report [tfl_check_spec()] put at `ERROR` or `WARNING`, the
#' text to paste into the agent's chat: which file, which report, what is
#' wrong where (each `error` and `warning` row, but the rows only the user
#' can settle, `settled_by` `"user"`), and what not to change --
#' the common rules are in `ai/AGENTS.md` and the instructions, which the
#' text names rather than repeats.  In English, or in Japanese
#' (`language = "ja"`); tflspec's own messages stay as they are.
#'
#' @param problems [tfl_check_spec()]'s result.
#' @param language `"en"` (default) or `"ja"` (`"Japanese"` too).
#' @param output_id The reports to write the text for; `NULL` (default):
#'   every report at `ERROR` or `WARNING`.
#' @return A character vector named by report id, one text a report (its
#'   lines joined with newlines); empty when no report needs a fix.
#' @seealso [tfl_check_spec()], [tfl_check_reports()]
#' @keywords internal
#' @export
tfl_check_fix_text <- function(problems, language = "en", output_id = NULL) {
  ja <- tolower(as.character(language)[1L]) %in% c("ja", "japanese", "\u65e5\u672c\u8a9e")
  rep <- tfl_check_reports(problems)
  rep <- rep[rep$level %in% c("ERROR", "WARNING"), , drop = FALSE]
  if (!is.null(output_id)) rep <- rep[rep$output_id %in% output_id, , drop = FALSE]
  if (!nrow(rep)) return(stats::setNames(character(), character()))
  od <- attr(problems, "outputs_dir") %||% NA_character_
  if (is.na(od)) od <- .study_path("outputs")
  kinds <- attr(problems, "kinds") %||% character()
  out <- character()
  for (i in seq_len(nrow(rep))) {
    id <- rep$output_id[i]
    file <- paste0(od, "/", id, ".yml")
    kind <- if (id %in% names(kinds)) kinds[[id]] else "table"
    ins <- if (identical(kind, "figure")) "ai/instructions-figure.md" else "ai/instructions-table.md"
    p <- problems[problems$level %in% c("error", "warning") &
                    (is.na(problems$output_id) | problems$output_id == id), , drop = FALSE]
    # (a row only the user can settle is not a fix for the agent, R/check_spec_rules.R)
    if ("settled_by" %in% names(p)) p <- p[!p$settled_by %in% "user", , drop = FALSE]
    if (!nrow(p)) next
    where <- ifelse(nzchar(p$item), paste0(p$part, ", ", p$item), p$part)
    items <- sprintf("- %s (%s): %s", toupper(p$level), where, p$message)
    # (a draft with warnings only is not refused)
    refused <- any(p$level %in% "error")
    txt <- if (ja) c(
      sprintf("\u4e0b\u66f8\u304d `%s`\uff08%s\uff09\u3092\u76f4\u3057\u3066\u304f\u3060\u3055\u3044\u3002%s", file, id,
              if (refused) "\u691c\u67fb\u3067\u53d7\u3051\u4ed8\u3051\u3089\u308c\u307e\u305b\u3093\u3067\u3057\u305f\u3002" else
                "\u30c1\u30a7\u30c3\u30af\u3067\u6b21\u306e\u3053\u3068\u304c\u898b\u3064\u304b\u308a\u307e\u3057\u305f\u3002"),
      sprintf("\u5f62\u306f `ai/AGENTS.md` \u3068 `%s` \u3092\u3082\u3046\u4e00\u5ea6\u8aad\u3093\u3067\u304f\u3060\u3055\u3044\u3002", ins),
      "\u4e0b\u306e\u9805\u76ee\u3060\u3051\u3092\u76f4\u3057\u3001\u305d\u308c\u4ee5\u5916\u3068 `ai:` \u306e\u90e8\u5206\u306f\u305d\u306e\u307e\u307e\u6b8b\u3057\u3066\u304f\u3060\u3055\u3044\u3002",
      "", items, "",
      "\u76f4\u3057\u3066\u4fdd\u5b58\u3057\u305f\u3089\u3001\u3053\u3053\u3067\u77e5\u3089\u305b\u3066\u304f\u3060\u3055\u3044\u3002\u4eba\u304c\u3082\u3046\u4e00\u5ea6\u691c\u67fb\u3057\u307e\u3059\u3002"
    ) else c(
      sprintf("Fix the draft `%s` (%s): %s.", file, id, if (refused) "the check refused it" else "the check found what follows"),
      sprintf("Read `ai/AGENTS.md` and `%s` again for the form.", ins),
      "Change only what is listed below; keep everything else, and the `ai:` block, as it is.",
      "", items, "",
      "When the file is saved, say so here; the person checks it again."
    )
    out[[id]] <- paste(txt, collapse = "\n")
  }
  out
}

.check_rows <- function(output_id = character(), part = character(), item = character(),
                        level = character(), message = character(), rule = NA_character_) {
  n <- max(length(output_id), length(part), length(item), length(level), length(message))
  r <- function(x) if (length(x) == n) as.character(x) else rep(as.character(x), length.out = n)
  if (n == 0L) return(data.frame(output_id = character(), part = character(), item = character(),
                            level = character(), message = character(), rule = character(),
                            stringsAsFactors = FALSE))
  data.frame(output_id = r(output_id), part = r(part), item = r(item), level = r(level),
             message = r(message), rule = r(rule), stringsAsFactors = FALSE)
}

# The key packages' installed versions
.check_versions <- function() {
  pk <- c("tflspec", "rtfreporter", "cards", "cardx", "ggplot2")
  v <- vapply(pk, function(p) {
    if (requireNamespace(p, quietly = TRUE)) as.character(.pkg_version(p)) else NA_character_
  }, "")
  data.frame(package = pk, installed = unname(v), stringsAsFactors = FALSE)
}

# A report's `data:` written as a map (`source`, `object`, `steps` ...),
# not as data rows: spec 1-10-1-1 (SR1336), its check's error 1-12-7-2
# (SR1339)
.data_map_check_text <- paste0(
  "data must be a list of data rows; the map form ({source: ..., object: ..., ",
  "steps: ...}) is no longer read: write each dataset as a row `- {id: <name>, from: <DATASET>, ...}`")

# Does the report file `f` write its `data:` as a map?
.file_data_is_map <- function(f) {
  y <- tryCatch(suppressWarnings(.yaml_read_file(f, handlers = list(r = function(x) x))),
                error = function(e) NULL)
  d <- if (is.list(y)) y[["data"]]
  is.list(d) && length(names(d)) > 0L && any(nzchar(names(d)))
}

# The check's sentence for a report with no `label:` (5-1-5-1-1): what it is,
# and where to write it (the app has the label as the report's Description)
.no_label_text <- paste0("the report has no `label:`: every report has one (its title, {OUTPUT_TITLE}); ",
                         "write it in `label:` (the report's Description in the app).")
