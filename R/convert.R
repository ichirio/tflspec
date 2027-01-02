# The one-time conversion of a study's sheets (the xlsx / JSON definition of
# tflspec 0.0.24 and tflplanner 0.0.2) to the YAML spec
# (_archive/spec-format-redesign-2026-10-14.md).  What cannot be carried
# over, or changes form, is listed in `_not_converted.yml`.

#' Convert a study's definition sheets to the YAML spec
#'
#' Reads the definition files of a study folder as tflplanner wrote them --
#' `study.yml`, `spec/table_spec.xlsx`, `spec/report_spec.xlsx`,
#' `spec/ard_definition.json`,
#' `spec/listing_figure_spec.xlsx`, `spec/figures/<id>.yml` -- and writes
#' the YAML spec to `to`: `study.yml`, `spec/data.yml`, `spec/defaults.yml`
#' (the study's code lists), `spec/toc.yml` and one `spec/outputs/<id>.yml`
#' a report.  The sheets hold reports only: nothing is written into a copy of
#' a series (`to`'s `spec/series/<series>/templates/`), and a row with no
#' `output_id` on the page and table sheets (a study-wide look row) is not
#' accepted: the conversion stops.  A look is edited per series, in that
#' series' copy
#' (`page_standard.yml`, `style_table.yml`).  (The `tokens` sheet's rows with no
#' report are the study's own values, `study.yml`'s `tokens:`: kept.)  Each report names its template: its
#' kind's page and look of a series
#' (`template: {name: [<series>/page_standard, <series>/style_table]}`)
#' or the template its `template` cell names; a report on the
#' templates sheet its template.  A report's style is the `template` cell of
#' its row on the `report` sheet (`tflspec_v1/page_small | tflspec_v1/style_table`), written back as
#' it is; a blank cell is its kind's style of the series.  `@<name>` rows on
#' the page sheets (a page configuration) are not accepted either.  The `study`
#' sheet's `rounding` is the study's `spec/options.yml` `rounding:`, which
#' keeps its `tokens:`.  A condition is R text in the sheets, whatever form the
#' YAML had (a map of variable and value, `{AESER: Y}`, is its R condition
#' there); written back it is `!r` text, one `!r` for each condition of a list,
#' not the map.  Loose files (a table and a report workbook alone)
#' convert too: `from` may be a folder holding them.  A report key the sheets
#' do not hold -- its `ai:`, the AI's assumptions and points to confirm --
#' is kept from the report's file in `to` it writes over.
#'
#' A table's `content:` (its layers) is made by `content_fn(spec,
#' output_id)` -- the bridge from the sheets to the plan's layers; without
#' one, the content is left empty and said so in `spec/_not_converted.yml`.
#' Cells that hold R (`where`, `derive`, `args`, `post`, `code`, `when`) are
#' kept as `!r` text and listed; `(none)` becomes `!unset`.
#'
#' Use, in R:
#' ```r
#' r <- tfl_convert_sheets_to_yaml("C:/studies/ABC-101", "C:/studies/ABC-101-yaml")
#' r$files                      # what was written
#' r$not_converted              # what was not, or changed form (also _not_converted.yml)
#' tfl_read_outputs(r$to)       # the reports, read back
#' ```
#'
#' @param from The study folder (or a folder of the definition files).
#' @param to The folder to write to (made if missing; `spec/` under it).
#' @param content_fn A function `(spec, output_id)` returning a list of
#'   [tfl_item()] for a table (a report's `output_id`).  `NULL`:
#'   the package's own conversion of the sheets to the layers.
#' @param overwrite Write over files already in `to`?  `FALSE`: a `to` that
#'   holds files (other than the copied series) is an error.
#' @param series The series whose styles a report with a blank `template`
#'   cell names (`<series>/page_standard`, and for a table or a figure its
#'   `style_table` or `style_figure`); nothing is written into it.
#'   `NULL` (the default): the one series `to` has copied.  It is looked
#'   for only when a report's `template` cell is blank: then none copied, or
#'   several, stop.
#' @return Invisibly, a list: `to`, `files` (paths written), `not_converted`
#'   (a data frame: `output`, `sheet`, `row`, `column`, `reason`, `value`).
#' @examples
#' from <- tempfile(); to <- tempfile(); to2 <- tempfile(); dir.create(from)
#' book <- file.path(from, "table_spec.xlsx")
#' file.copy(system.file("extdata", "ard-spec", "DM.xlsx", package = "tflspec"),
#'           book)
#' r <- tfl_convert_sheets_to_yaml(from, to, series = "tflspec_v1")
#' names(tfl_read_outputs(r$to))  # the reports, read back
#' head(r$not_converted)          # what was not carried over as it was
#' # the same from sheets already in R
#' sheets <- list(table = tfl_read_table_spec(book))
#' tfl_yaml_from_sheets(sheets, to2, series = "tflspec_v1")
#' unlink(c(from, to, to2), recursive = TRUE)
#' @export
tfl_convert_sheets_to_yaml <- function(from, to, content_fn = NULL, overwrite = FALSE,
                                       series = NULL) {
  if (!dir.exists(from)) stop("tfl_convert_sheets_to_yaml(): no folder ", from, call. = FALSE)
  src <- .conv_sources(from)
  if (!length(src$books) && is.null(src$ard) && is.null(src$lf) && !length(src$figs)) {
    stop("tfl_convert_sheets_to_yaml(): no definition file in ", from, call. = FALSE)
  }
  sheets <- list(
    table = if (length(src$books)) tfl_read_table_spec(src$books),
    planner = .conv_read_planner_sheet(src$books),
    ard = if (!is.null(src$ard)) .conv_read_ard(src$ard),
    listing = if (!is.null(src$lf)) .conv_read_lf(src$lf),
    figures = lapply(src$figs, .conv_read_fig),
    # (with its folder: the settings the study's series declare are known)
    study = if (!is.null(src$study)) {
      structure(.yaml_read(src$study), study_dir = normalizePath(dirname(src$study), "/"))
    } else list())
  tfl_yaml_from_sheets(sheets, to, content_fn = content_fn, overwrite = overwrite,
                       series = series)
}

#' @rdname tfl_convert_sheets_to_yaml
#' @param sheets The definition as objects, a list: `table` (a
#'   `tfl_table_spec`, or its sheets; the report sheets with them),
#'   `planner` (tflplanner's `_tflplanner` sheet: the report list), `ard`
#'   (the ARD sheets), `listing` (`listings`,
#'   `listing_cols`), `figures` (a figure's design list, by id), `study`
#'   (study.yml's fields), `templates`, `template_rows` and `template_maps`
#'   (the template reports: [tfl_sheets_from_yaml()]; an argument named on
#'   `template_maps` has its YAML in its `template_rows` row, and so have the
#'   report's own `data:` rows, `analysis:` and `content:` cards (named
#'   `.data`, `.analysis`, `.content`; when the sheets do not name them, those
#'   of the report's file already in `to` are kept).  A name on
#'   `template_maps` with no `template_rows` row is taken from the report's
#'   file already in `to`, else named in a warning of class
#'   `tflspec_sheets_not_kept` and a note), `study_codelists`
#'   (the study's code lists, written to `spec/defaults.yml` `codelists:`,
#'   each in its `order`; without it, the lists of the `spec/defaults.yml`
#'   already in `to`, else the lists the reports refer to named in a warning
#'   and a note), `study_options` (`tokens`: the company's tokens of
#'   `spec/options.yml`), `not_converted` ([tfl_sheets_from_yaml()]'s notes
#'   on what the sheets could not hold: listed in `_not_converted.yml` too,
#'   with one message saying how many).  What the app holds, or what the
#'   workbooks read as.
#' @export
tfl_yaml_from_sheets <- function(sheets, to, content_fn = NULL, overwrite = FALSE,
                                 series = NULL) {
  # a cell's line breaks as the YAML's (Excel keeps a cell's as CRLF): every
  # sheet's text, before the bridge reads it (a header's "{col}\r\n(N={n})")
  sheets[c("table", "ard", "listing")] <- lapply(sheets[c("table", "ard", "listing")], .conv_lf_sheets)
  # a table's font size is its plan's (plan_style()), not the document's
  # rtf_tables(): the report sheet's table_font_size_half_points onto the
  # style sheet (where it is blank)
  if (!is.null(sheets$table)) sheets$table <- .conv_font_to_style(sheets$table)
  sp <- sheets$table
  plan <- sheets$planner
  ard <- sheets$ard
  lf <- sheets$listing
  figs <- sheets$figures %||% list()
  meta <- sheets[["study"]] %||% list()
  # (an old form the sheets' study carries is not written: R/spec_old_forms.R)
  # (its folder, where the sheets came from a study: attribute study_dir;
  # none, and only the old `settings:` keys stop)
  .study_yml_form_check(meta, attr(meta, "study_dir"))
  # the study sheet's rows no table spec reads (study.yml's `settings:` keys
  # of the app's own: the treatment variable ...) are not the bridge's: set
  # aside here and written back to settings below, not a stop (#689).  The
  # value as the study.yml had it (sheets$study) where the row says the same.
  extra_settings <- list()
  if (!is.null(sp$study) && nrow(sp$study)) {
    # (only a key study.yml really had: a typed key the study never had still
    # reaches the bridge's stop, "The `study` sheet has a key it does not read")
    ex <- !is.na(sp$study$key) & !sp$study$key %in% names(.ard_spec_study_keys) &
      sp$study$key %in% names(meta$settings)
    if (any(ex)) {
      for (i in which(ex)) {
        k <- sp$study$key[i]
        v <- sp$study$value[i]
        orig <- meta$settings[[k]]
        if (!is.null(orig) && identical(.sheet_cell(orig), v)) v <- orig
        extra_settings[k] <- list(v)
      }
      sp$study <- sp$study[!ex, , drop = FALSE]
    }
  }
  # (the study's copy of its series is there first: not what is written over)
  if (dir.exists(to) && !overwrite &&
      length(setdiff(list.files(to, recursive = TRUE, full.names = TRUE),
                     list.files(.study_series_root(to), recursive = TRUE, full.names = TRUE)))) {
    stop("tfl_yaml_from_sheets(): ", to, " is not empty (overwrite = TRUE to write over it).",
         call. = FALSE)
  }
  # a list of the study's that a report refers to must not vanish: stops
  # before anything is written (SR0612)
  if ("study_codelists" %in% names(sheets)) {
    old_file <- file.path(to, "spec", "defaults.yml")
    old_cl <- if (file.exists(old_file)) {
      tryCatch(names(.yaml_read(old_file, handlers = .yaml_handlers())$codelists), error = function(e) NULL)
    }
    .conv_codelists_gone_stop(old_cl, names(.conv_study_codelists(sheets$study_codelists)),
                              sp$codelists)
  }
  # the series whose styles the reports name (a name only: nothing is
  # written into its copy), looked for only when a report needs it -- a
  # blank `template` cell; a study of several series whose reports all
  # name theirs needs none (#1076)
  if (!is.null(series)) ser <- .conv_series(to, series) else delayedAssign("ser", .conv_series(to))
  # the package's bridge: a report's own rows (own = TRUE) -- a report's
  # file says only what is its own; a content_fn given is called
  # (spec, output_id)
  if (is.null(content_fn)) {
    bridge <- .bridge_fn(".plan_content_from_sheets")
    if (!is.null(bridge)) {
      # (with the ARD definition: the orders the code lists give, which the
      # ARD already has, are not written into the report's file)
      # (the table sheets checked once for the call, not once a report:
      # every report's bridge checked the whole study's sheets, tflspec#1377)
      checked <- .conv_checked_spec()
      content_fn <- function(sp, id) {
        bridge(checked(sp), id, own = TRUE, ard_spec = if (length(ard$analyses)) ard)
      }
    }
  }
  nc <- .nc_new()
  note <- function(output, sheet, row, column, reason, value = NA) {
    nc$rows[[length(nc$rows) + 1L]] <<- data.frame(
      output = .na_scalar(output), sheet = sheet, row = as.character(row),
      column = .na_scalar(column), reason = reason,
      value = if (is.null(value)) NA_character_ else .na_scalar(as.character(value)[1L]),
      stringsAsFactors = FALSE)
  }


  files <- character()
  put <- function(rel, x) {
    # (data.yml, defaults.yml and toc.yml carry the SPEC's version, SR0011)
    if (rel %in% .study_path(c("data", "defaults", "toc")) && (is.null(names(x)) || !"spec_version" %in% names(x))) {
      x <- c(list(spec_version = .spec_version), if (length(x)) x)
    }
    f <- file.path(to, rel)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    .write_utf8_lf(yaml::as.yaml(x, indent.mapping.sequence = TRUE, handlers = .yaml_out_handlers()), f)
    files <<- c(files, f)
  }

  # study.yml: the meta, the ARD's study keys, and the
  # version stamp (the spec's version, the packages' when written)
  study <- meta[setdiff(names(meta), c("created", "updated", "tflplanner"))]
  study$spec_version <- .spec_version
  study$packages <- .spec_packages()
  # the table / report workbooks' study sheet (output_path, program_dir):
  # the study's settings; its rounding is the study's (spec/options.yml
  # `rounding:`), written below
  if (!is.null(sp$study) && nrow(sp$study)) {
    st <- sp$study[!is.na(sp$study$key) & !is.na(sp$study$value) & sp$study$key != "rounding", ,
                   drop = FALSE]
    # (the study's page is its series' `standard`, no named set: R/spec_old_forms.R)
    if ("style" %in% st$key) {
      .old_form_stop("settings_style", "tfl_yaml_from_sheets()", was = "the `study` sheet's `style` row")
    }
    if (nrow(st)) study$settings <- stats::setNames(as.list(st$value), st$key)
  }
  # every report's file and program (the report sheet's study row: "{output_id}.rtf")
  if (!is.null(sp$report) && nrow(sp$report)) {
    dr <- sp$report[is.na(sp$report$output_id) | !nzchar(sp$report$output_id), , drop = FALSE]
    for (k in c("file", "program")) {
      if (nrow(dr) && k %in% names(dr) && !is.na(dr[[k]][1L])) study$settings[[k]] <- dr[[k]][1L]
    }
  }
  for (k in names(extra_settings)) {
    v <- extra_settings[[k]]
    if (!is.null(v) && !(is.atomic(v) && length(v) == 1L && is.na(v))) {
      study$settings[[k]] <- extra_settings[[k]]
    }
  }
  if (!is.null(ard$study) && nrow(ard$study)) {
    keys <- stats::setNames(as.list(ard$study$value), ard$study$key)
    # (the ARD's study keys are study.yml `keys:`, a closed list: its
    # `rounding` is an old form, the study's options.yml `rounding:`; R/spec_keys.R)
    .spec_keys_raise(.spec_keys_find(keys, "keys", "the ARD sheets' study sheet", "keys",
                                     ok = c(.spec_keys_of("keys"), "adam_levels")))
    keys <- keys[!vapply(keys, is.na, NA)]
    # (adam_levels is a setting: the ARD's study sheet only carries it)
    if (!is.null(keys$adam_levels) && is.null(study$settings$adam_levels)) {
      study$settings$adam_levels <- keys$adam_levels
    }
    keys$adam_levels <- NULL
    if (length(keys)) study$keys <- keys
  }
  if (!is.null(plan)) {
    srow <- plan[is.na(plan$output_id) | !nzchar(plan$output_id), , drop = FALSE]
    # (an old sheet's code of the study: not moved, said)
    if (any(!is.na(srow$setup_code) & nzchar(trimws(srow$setup_code)))) {
      .old_form_stop("study_setup", "tfl_yaml_from_sheets()",
                     was = "the `_tflplanner` sheet's `setup_code`")
    }
  }

  # spec/data.yml: the data catalog
  if (!is.null(ard)) {
    data <- list()
    if (nrow(ard$datasets)) data$datasets <- .conv_rows(ard$datasets, note, NA, "datasets", r_cols = "then")
    if (nrow(ard$populations)) {
      data$populations <- .conv_rows(ard$populations, note, NA, "populations",
                                     r_cols = c("where", "derive"), rename = c(population_id = "id"))
    }
    # the named sets of records
    if (!is.null(ard$records) && nrow(ard$records)) {
      data$records <- .conv_rows(ard$records, note, NA, "records", r_cols = "where",
                                 rename = c(record_id = "id"))
    }
    # the study's named values (no output_id)
    ob <- ard$objects
    if (!is.null(ob) && nrow(ob)) {
      ob <- ob[is.na(ob$output_id), , drop = FALSE]
      if (nrow(ob)) data$objects <- .conv_rows(ob, note, NA, "objects", r_cols = "code",
                                               rename = c(object_id = "id"))
    }
    # condition-defined groups: a group each, its levels in the sheet's order
    if (!is.null(ard$groups) && nrow(ard$groups)) {
      gs <- ard$groups
      data$groups <- lapply(unique(gs$group_id), function(g) {
        d <- gs[gs$group_id == g, , drop = FALSE]
        Filter(Negate(is.null), list(
          id = g, label = if (!is.na(d$label[1L])) d$label[1L],
          levels = lapply(seq_len(nrow(d)), function(k) Filter(Negate(is.null), list(
            level = if (!is.na(d$level[k])) d$level[k] else "",
            where = if (!is.na(d$where[k])) tfl_r(d$where[k]))))))
      })
    }
    put(.study_path("data"), data)
  }

  # the report-half sheets by scope: each report's rows.  A row with no
  # `output_id` is a study-wide look row, which the sheets no longer hold: a
  # look is edited per series (an old form, stopped)
  .conv_study_rows_stop(sp, "tfl_yaml_from_sheets()")
  scope <- .conv_scope
  # the `@<name>` rows (a page configuration of the sheets) are an old form:
  # a study's other style is a definition of its copied series (Q-C)
  pats <- unique(unlist(lapply(.ard_spec_pattern_sheets, function(s) {
    d <- sp[[s]]
    if (is.null(d) || !nrow(d) || is.null(d$output_id)) return(character())
    oid <- d$output_id
    oid[!is.na(oid) & startsWith(oid, "@")]
  })))
  if (length(pats)) {
    # (named without the series lookup, which would stop first on a folder
    # with no copy: review 2026-12-06 C, L3)
    sn <- series %||% "<series>"
    .old_form_stop("sheet_style_rows", "tfl_yaml_from_sheets()",
                   was = sprintf("the page sheets' rows of %s (a page configuration of the sheets)",
                                 paste(sQuote(pats, FALSE), collapse = ", ")),
                   instead = sprintf(paste0("a study's other style is a definition of its copy of the ",
                                            "series (spec/series/%s/templates/<name>.yml, `extends: ",
                                            "standard`), which a report's `template` cell names ",
                                            "(`%s/<name>`); remove the rows"), sn, sn))
  }
  page_of <- function(id) .conv_page(sp, id, scope, note)
  # the tokens sheet's rows with no report are the study's own values: study.yml's
  # `tokens:` (the study's own file, not a series copy; not a look row)
  if (!is.null(sp) && is.data.frame(sp$tokens) && !is.null(sp$tokens$output_id) &&
      (nrow(sp$tokens) || !is.null(sheets$study_options))) {
    d <- sp$tokens[is.na(sp$tokens$output_id) | !nzchar(sp$tokens$output_id), , drop = FALSE]
    tk <- list()
    for (i in seq_len(nrow(d))) {
      v <- .conv_text(.conv_cell(d$value[i], "value", character(), character(), note, NA_character_, "tokens", i),
                      unquote = FALSE)
      # (a named row with a blank value is the value ''; deleting the row drops it)
      if (is.null(v) && !is.na(d$name[i]) && nzchar(trimws(d$name[i]))) v <- ""
      if (!is.null(v)) tk[[d$name[i]]] <- v
    }
    tk <- .tokens_not_company(tk, file.path(to, tfl_study_layout()[["spec"]]), sheets$study_options$tokens)
    # (sheets from tfl_sheets_from_spec() -- they carry `study_options` --
    # hold all of the study's own tokens: their rows are the study's tokens,
    # none left is none, a value set back to the company's is the
    # company's; review 2026-12-06 C, L5.  Other sheets add to study.yml's.)
    if (!is.null(sheets$study_options)) {
      study$tokens <- if (length(tk)) tk
    } else if (length(tk)) {
      study$tokens <- tk
    }
  }
  put(.study_path("study"), study)
  defaults <- list()
  # the study's code lists (the study_codelists sheet), each in its order;
  # sheets without that element (made by hand, an older caller): the lists
  # of the defaults.yml being written over, else the lists the reports'
  # `list` cells name are said (a warning and a note), not lost in silence
  scl <- .conv_study_codelists(sheets$study_codelists)
  if (!"study_codelists" %in% names(sheets)) {
    old <- .study_path("defaults", to)
    scl <- if (file.exists(old)) {
      tryCatch(.yaml_read(old, handlers = .yaml_handlers())$codelists, error = function(e) NULL)
    }
    named <- if (!is.null(sp$codelists) && !is.null(sp$codelists[["list"]])) {
      lc <- trimws(as.character(sp$codelists[["list"]]))
      unique(trimws(sub(":.*$", "", lc[!is.na(lc) & nzchar(lc)])))
    }
    gone <- setdiff(named, names(scl))
    if (length(gone)) {
      warning(sprintf(paste0("tfl_yaml_from_sheets(): the sheets have no study_codelists and %s has none ",
                             "of the study's lists the reports refer to: %s (spec/defaults.yml `codelists:`)"),
                      old, paste(gone, collapse = ", ")), call. = FALSE)
      note(NA_character_, "study_codelists", NA, NA, paste0(
        "the study's lists the reports refer to are not in the sheets (no study_codelists) nor in the ",
        "defaults.yml written over: ", paste(gone, collapse = ", ")))
    }
  }
  if (length(scl)) defaults$codelists <- scl
  put(.study_path("defaults"), if (length(defaults)) defaults else .conv_empty_map)
  # spec/options.yml: the study sheet's rounding.  Only `rounding:` is
  # written; a file there keeps its `tokens:` (the sheets have none)
  if (!is.null(sp)) {
    of <- .options_yml_set_rounding(file.path(to, tfl_study_layout()[["spec"]]), .study_rounding(sp, default = FALSE))
    if (!is.null(of)) files <- c(files, of)
  }
  # (the reports read below: a reference's rows are the study's lists')
  if (!is.null(sp)) {
    # (with the names only its series copies have, as the study's read)
    attr(sp, "study_codelists") <- tryCatch(suppressWarnings(
      .study_codelists_with_series(.study_codelists_read(scl), file.path(to, tfl_study_layout()[["spec"]]))), error = function(e) {
      # (said, not passed over: the reports' references are then not made
      # into the study's rows, and the study's read will stop on the same)
      note(NA_character_, "study_codelists", NA, NA, paste0(
        "the study's lists cannot be read, so the reports' references to them are not made into rows: ",
        .ai_one_line(conditionMessage(e))))
      NULL
    })
  }

  # spec/toc.yml and spec/outputs/<id>.yml
  ids <- character()
  if (!is.null(plan)) ids <- plan$output_id[!is.na(plan$output_id) & nzchar(plan$output_id)]
  table_ids <- unlist(lapply(names(.ard_spec_schema()), function(s) {
    d <- sp[[s]]
    if (is.null(d) || !nrow(d) || is.null(d$output_id)) return(character())
    d$output_id[!is.na(d$output_id) & !startsWith(d$output_id, "@")]
  }))
  ids <- unique(c(ids, if (!is.null(sp$report)) sp$report$output_id[!is.na(sp$report$output_id) & !startsWith(sp$report$output_id, "@")],
                  table_ids,
                  if (!is.null(ard)) ard$analyses$output_id, if (!is.null(lf)) lf$listings$output_id,
                  names(figs)))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  toc <- list()
  decoded <- NULL
  # (the TOC being written over: its labels, to tell a report's own label
  # the sheets did not change, and its reports' files, #1379)
  old_toc <- .conv_old_toc(to)
  for (id in ids) {
    prow <- if (!is.null(plan)) plan[!is.na(plan$output_id) & plan$output_id == id, , drop = FALSE] else NULL
    rrow <- scope(sp$report, id)
    kind <- if (nrow(rrow) && !is.na(rrow$type[1L])) rrow$type[1L] else
      if (id %in% names(figs)) "figure" else if (!is.null(lf) && id %in% lf$listings$output_id) "listing" else "table"
    if (identical(kind, "user")) { note(id, "report", id, "type", "a report of type user is converted as a table whose data is its code"); kind <- "table" }
    entry <- list(id = id, kind = kind)
    if (!is.null(prow) && nrow(prow)) {
      if (!is.na(prow$description[1L])) entry$label <- prow$description[1L]
      if (!is.na(prow$section[1L])) entry$section <- prow$section[1L]
      if (!is.na(prow$population[1L])) entry$population <- prow$population[1L]
      if (!is.na(prow$batches[1L])) entry$sets <- .conv_split(prow$batches[1L])
      if (!is.na(prow$datasets[1L])) entry$datasets <- .conv_split(prow$datasets[1L])
    }
    if (nrow(rrow)) for (k in c("file", "program")) if (!is.na(rrow[[k]][1L])) entry[[k]] <- rrow[[k]][1L]
    toc[[length(toc) + 1L]] <- entry

    # a report on the templates sheet is a template report again
    tr <- sheets$templates
    is_tpl <- is.data.frame(tr) && id %in% tr$output_id
    out <- .conv_output(id, kind, entry, sp, ard, lf, figs[[id]], prow, scope, page_of, content_fn, note,
                        template = is_tpl, series = ser)
    if (is_tpl) {
      # (the items the other sheets would make of an empty report are not its own)
      # (its condition rows: the conditions sheet's with a blank analysis_id)
      # (the arguments the other cells cannot hold -- maps, lists of maps,
      # `~` -- are template_rows rows of YAML, named on template_maps, #1373)
      tm <- sheets$template_maps
      # (the templates sheet decoded once for the call, at the first template
      # report as before: each report decoded every report, tflspec#1377)
      if (is.null(decoded)) {
        decoded <- .with_conditions_kept(function() .tpl_sheets_decode(tr, sheets$template_rows, ard$conditions, tm))
      } else {
        .conditions_again(decoded$conditions)
      }
      out$template <- decoded$value[[id]]$template
      out$content <- list()
      out$data <- NULL
      # (in the report file's order, else the template's; a map that sheets
      # made before #1373 do not hold: the report's file being written over
      # gives it back, else it is said)
      maps <- if (is.data.frame(tm) && nrow(tm)) tm$param[tm$output_id %in% id] else character()
      maps <- setdiff(maps, .tpl_own_params)
      out$template <- .tpl_maps_back(out$template, file.path(.study_path("outputs", to), paste0(id, ".yml")),
                                     maps, id, note, study_dir = to)
      # (its own cards, analysis rows and data rows: its template_rows rows
      # of YAML, #1379; sheets made before that hold none: the report's file
      # being written over gives them back)
      own <- .tpl_own_in(out, sheets$template_rows, tm, study_dir = to)
      out <- own %||% .tpl_own_back(out, file.path(.study_path("outputs", to), paste0(id, ".yml")))
      # (the planner's set and the template report's set -- its argument,
      # else the template's default: .report_set() -- one, A2-T)
      ta <- .report_set(out)
      if (!is.null(entry$population) && !identical(ta, as.character(entry$population))) {
        note(id, "report", id, "population", sprintf(paste0(
          "the planner's analysis set %s is not the template report's set (%s: the templates ",
          "sheet's population column, else the template's default): the template's is kept"), entry$population,
          if (is.na(ta)) "none" else ta))
      }
    }
    # (a row with a fixed line's number changes that line of the report's
    # style: under `first:` / `last:` again, as the sheets wrote it)
    out$page <- .conv_page_blocks(out, to, note)
    f <- file.path(.study_path("outputs", to), paste0(id, ".yml"))
    # (what the report's file being written over has that no sheet holds --
    # its `ai:`, the AI's assumptions and points to confirm -- stays as the
    # file had it)
    out <- .conv_keep_unheld(out, f)
    # (the file's own label and its items' order, where the sheets did not
    # change them, #1379)
    out <- .conv_keep_form(out, f, old_toc[id])
    tfl_write_output(out, f)
    files <- c(files, f)
  }
  put(.study_path("toc"), list(outputs = toc))
  .conv_unheld_left(to, ids)

  # what tfl_sheets_from_yaml() could not hold (its `not_converted`: output,
  # part, reason) is listed with the rest, and said once; a study that lost
  # nothing says nothing
  sh_nc <- sheets$not_converted
  if (is.data.frame(sh_nc) && nrow(sh_nc) && all(c("output", "part", "reason") %in% names(sh_nc))) {
    for (i in seq_len(nrow(sh_nc))) note(sh_nc$output[i], sh_nc$part[i], NA, NA, sh_nc$reason[i])
    message(sprintf(paste0("tfl_yaml_from_sheets(): %d part%s of the spec the sheets could not hold %s ",
                           "listed in spec/_not_converted.yml."),
                    nrow(sh_nc), if (nrow(sh_nc) == 1L) "" else "s",
                    if (nrow(sh_nc) == 1L) "is" else "are"))
  }
  nc_df <- .nc_frame(nc)
  put(file.path(tfl_study_layout()[["spec"]], "_not_converted.yml"), list(not_converted = lapply(seq_len(nrow(nc_df)), function(i) as.list(nc_df[i, ]))))
  invisible(list(to = to, files = files, not_converted = nc_df))
}

# The report keys the sheets hold: tfl_yaml_from_sheets() writes them from
# the sheets.  A report key not among them (.output_keys: today `ai:`, the
# AI's assumptions and points to confirm) is no sheet's, so the report's
# file being written over keeps it: .conv_keep_unheld()
.conv_sheet_keys <- c("spec_version", "id", "kind", "label", "template", "codelists", "data",
                      "analysis", "content", "tokens", "page", "figure", "ggplot2_version", "note")

# A report `out` from the sheets with the report keys no sheet holds taken
# from the report's file `f` it is written over, as that file has them (the
# same id); no file, or a file of another report: `out` as it is
.conv_keep_unheld <- function(out, f) {
  if (!file.exists(f)) return(out)
  old <- tryCatch(tfl_read_output(f), error = function(e) NULL)
  if (!inherits(old, "tfl_output") || !identical(old$id, out$id)) return(out)
  keep <- setdiff(intersect(.output_keys$key, names(old)), c(.conv_sheet_keys, names(out)))
  for (k in keep) if (!is.null(old[[k]])) out[k] <- list(old[[k]])
  out
}

# The labels of the TOC being written over in the study folder `to`, by
# report id (NA: a report with none); none when there is no TOC
.conv_old_toc <- function(to) {
  f <- .study_path("toc", to)
  y <- if (file.exists(f)) tryCatch(.yaml_read(f), error = function(e) NULL)
  ents <- Filter(function(e) is.list(e) && is.character(e$id) && length(e$id) == 1L, y$outputs %||% list())
  if (!length(ents)) return(stats::setNames(character(), character()))
  stats::setNames(vapply(ents, function(e) {
    lb <- e$label
    if (is.character(lb) && length(lb) == 1L) lb else NA_character_
  }, ""), vapply(ents, `[[`, "", "id"))
}

# The form of the report's file `f` being written over that the sheets do
# not hold, kept where the sheets did not change it: the file's own
# `label`, when the sheets' label (one a report: the TOC's) is the label
# of the TOC being written over (`toc_label`); and the file's order of the
# content's items, when the sheets give the same items in another order
# (they write plan_levels() before plan_labels()).  No file, or a file of
# another report: `out` as it is.
.conv_keep_form <- function(out, f, toc_label = NA_character_) {
  if (!file.exists(f)) return(out)
  old <- tryCatch(tfl_read_output(f), error = function(e) NULL)
  if (!inherits(old, "tfl_output") || !identical(old$id, out$id)) return(out)
  lb <- old$label
  if (length(toc_label) == 1L && !is.na(toc_label) && identical(out$label, unname(toc_label)) &&
      is.character(lb) && length(lb) == 1L && !is.na(lb) && !identical(lb, out$label)) {
    out$label <- lb
  }
  a <- out$content
  b <- old$content
  items <- function(x) is.list(x) && !is.object(x) && is.null(names(x)) && length(x) > 1L
  if (items(a) && items(b) && length(a) == length(b)) {
    key <- function(x) lapply(x, function(it) .items_to_list(list(it)))
    ka <- key(a)
    kb <- key(b)
    at <- integer()
    for (k in kb) {
      m <- which(vapply(ka, identical, NA, k))
      m <- setdiff(m, at)
      if (!length(m)) {
        at <- NULL
        break
      }
      at <- c(at, m[1L])
    }
    if (!is.null(at)) out$content <- a[at]
  }
  out
}

# The reports' files the sheets no longer name (a report whose id the
# sheets changed, or took out) with report keys no sheet holds (`ai:`):
# kept by no report written now, said by name (spec 10-2-1-5-1)
.conv_unheld_left <- function(to, ids) {
  dir <- .study_path("outputs", to)
  fs <- list.files(dir, "[.]yml$", full.names = TRUE)
  fs <- fs[!tools::file_path_sans_ext(basename(fs)) %in% ids]
  said <- character()
  for (f in fs) {
    old <- tryCatch(tfl_read_output(f), error = function(e) NULL)
    if (!inherits(old, "tfl_output") || old$id %in% ids) next
    keys <- setdiff(intersect(.output_keys$key, names(old)), .conv_sheet_keys)
    keys <- keys[!vapply(old[keys], is.null, NA)]
    if (length(keys)) {
      said <- c(said, sprintf("%s (%s)", old$id, paste0("`", keys, ":`", collapse = ", ")))
    }
  }
  if (length(said)) {
    message(sprintf(paste0("tfl_yaml_from_sheets(): %s: what no sheet holds is not carried to another ",
                           "report (a report renamed on the sheets keeps none of it); its file is left as it was."),
                    paste(said, collapse = "; ")))
  }
  invisible(said)
}

# -- sources ------------------------------------------------------------------

.conv_sources <- function(from) {
  sp <- if (dir.exists(file.path(from, tfl_study_layout()[["spec"]]))) file.path(from, tfl_study_layout()[["spec"]]) else from
  books <- file.path(sp, c("table_spec.xlsx", "report_spec.xlsx"))
  books <- books[file.exists(books)]
  ard <- file.path(sp, "ard_definition.json")
  ard <- ard[file.exists(ard)]
  # (the ARD definition workbook is an old form: spec 10-3 is gone)
  if (!length(ard) && file.exists(file.path(sp, "ard_spec.xlsx"))) {
    stop("spec/ard_spec.xlsx: the ARD definition workbook is an old form; ",
         "the ARD definition is spec/ard_definition.json.", call. = FALSE)
  }
  lf <- file.path(sp, "listing_figure_spec.xlsx")
  figs <- list.files(file.path(sp, "figures"), "\\.ya?ml$", full.names = TRUE)
  study <- .study_path("study", from)
  list(books = books, ard = if (length(ard)) ard[1L],
       lf = if (file.exists(lf)) lf,
       figs = stats::setNames(as.list(figs), tools::file_path_sans_ext(basename(figs))),
       study = if (file.exists(study)) study)
}

# the ARD definition, JSON (columns as arrays): the sheets as data frames
# of text
.conv_read_ard <- function(path) {
  j <- .yaml_read(path)
  out <- lapply(names(.ard_spec_sheets), function(s) {
    d <- j[[s]]
    cols <- .ard_spec_sheets[[s]]
    if (is.null(d) || !length(d)) return(data.frame(matrix(character(), 0, length(cols), dimnames = list(NULL, cols)), stringsAsFactors = FALSE))
    n <- max(vapply(d, length, 1L))
    df <- as.data.frame(lapply(d, function(v) { v <- as.character(unlist(lapply(v, function(x) if (is.null(x)) NA_character_ else x))); length(v) <- n; v }),
                        stringsAsFactors = FALSE, check.names = FALSE)
    for (c in setdiff(cols, names(df))) df[[c]] <- rep(NA_character_, nrow(df))
    if ("output_id" %in% names(df) && !"output_id" %in% cols) cols <- c("output_id", cols)
    df[intersect(c(cols, setdiff(names(df), cols)), names(df))]
  })
  names(out) <- names(.ard_spec_sheets)
  out
}

# tflplanner's own sheet of the report workbook (the report list): not a
# spec sheet, read as it is
.conv_read_planner_sheet <- function(books) {
  for (f in books) {
    sh <- intersect(c("_tflplanner", "_rtfplanner"), readxl::excel_sheets(f))
    if (length(sh)) {
      d <- as.data.frame(readxl::read_excel(f, sh[1L], col_types = "text"), stringsAsFactors = FALSE)
      for (cn in c("output_id", "description", "process_code", "section",
                   "population", "datasets", "batches")) if (!cn %in% names(d)) d[[cn]] <- NA_character_
      d$output_id <- trimws(d$output_id)
      return(d)
    }
  }
  NULL
}

.conv_read_lf <- function(path) {
  sheets <- readxl::excel_sheets(path)
  rd <- function(s) if (s %in% sheets) as.data.frame(readxl::read_excel(path, s, col_types = "text"), stringsAsFactors = FALSE) else NULL
  list(listings = rd("listings"), listing_cols = rd("listing_cols"), figures = rd("figures"))
}

# -- pieces -------------------------------------------------------------------

.conv_split <- function(v) {
  if (is.na(v) || !nzchar(trimws(v))) return(NULL)
  x <- trimws(strsplit(v, "|", fixed = TRUE)[[1L]])
  x[nzchar(x)]
}

# one cell: NA left out, "(none)" an unset, R text an !r (noted), "|" lists split
.conv_cell <- function(v, col, r_cols, list_cols, note, output, sheet, row) {
  if (is.null(v) || is.na(v) || !nzchar(trimws(v))) return(NULL)
  v <- gsub("\r\n", "\n", v, fixed = TRUE)   # a cell's line ends as the YAML's
  v <- gsub("\r", "\n", v, fixed = TRUE)
  if (identical(trimws(v), "(none)")) return(tfl_unset())
  if (col %in% r_cols) {
    note(output, sheet, row, col, "kept as R text (!r)", v)
    return(tfl_r(v))
  }
  if (col %in% list_cols) return(as.list(.conv_split(v)))
  # (a number or a logical only in a column whose type says so: a text that
  # looks like one -- '1.10', '007', 'TRUE', a token, a title -- stays text)
  ty <- .conv_col_types()[col]
  if (is.na(ty)) return(v)
  if (identical(unname(ty), "bool")) return(if (v %in% c("TRUE", "FALSE")) identical(v, "TRUE") else v)
  n <- suppressWarnings(as.numeric(v))
  if (!is.na(n) && grepl("^-?[0-9.]+$", v)) return(if (n == round(n) && !grepl("[.]", v)) as.integer(n) else n)
  v
}

# The sheet columns that hold a number (`int`, `num`) or a logical (`bool`):
# the table sheets' columns .ard_spec_types types the same in every sheet
# that has them, and the ARD sheets' own (`overall`, `optional`, `missing_row`)
# and the listing columns' `width`.  Any other column is text, as written.
# (made once: it is the same table for every cell)
.conv_col_types_memo <- new.env(parent = emptyenv())

.conv_col_types <- function() {
  if (is.null(.conv_col_types_memo$v)) .conv_col_types_memo$v <- .conv_col_types_make()
  .conv_col_types_memo$v
}

.conv_col_types_make <- function() {
  all <- unlist(unname(lapply(.ard_spec_types, function(t) t)))
  one <- vapply(split(unname(all), names(all)), function(v) {
    if (length(unique(v)) == 1L && v[[1L]] %in% c("int", "num", "bool")) v[[1L]] else NA_character_
  }, "")
  one <- one[!is.na(one)]
  c(one, c(overall = "bool", optional = "bool", missing_row = "bool", width = "num",
    collapse_repeats = "bool", wrap = "bool"))
}

# An item's condition rows (a data frame, .item_cond_rows()) as YAML's list
# of maps: a blank cell no key, `where` an R condition (!r)
.cond_rows_yaml <- function(cd) {
  lapply(seq_len(nrow(cd)), function(k) {
    m <- list()
    for (p in names(cd)) {
      v <- cd[[p]][k]
      if (is.na(v) || !nzchar(trimws(v))) next
      m[[p]] <- if (p == "where") tfl_r(v) else v
    }
    m
  })
}

# the rows of a sheet as a list of maps (column -> value), NA cells left out
.conv_rows <- function(d, note, output, sheet, r_cols = character(), list_cols = character(),
                       rename = character(), drop = "output_id") {
  if (is.null(d) || !nrow(d)) return(list())
  cols <- setdiff(names(d), drop)
  lapply(seq_len(nrow(d)), function(i) {
    if ("note" %in% drop && "note" %in% names(d) && !is.na(d$note[i]) && nzchar(trimws(d$note[i]))) {
      note(output, sheet, i, "note", "a row's note is not kept here (its row is a call's arguments)", d$note[i])
    }
    m <- list()
    for (cn in cols) {
      v <- .conv_cell(d[[cn]][i], cn, r_cols, list_cols, note, output, sheet, i)
      if (!is.null(v)) m[[if (cn %in% names(rename)) rename[[cn]] else cn]] <- v
    }
    m
  })
}

# The rows of the analysis_data sheet of report `id` as its data: items, a row
# an item in the rows' order: the bridge's (.conv_output()) and tflplanner's,
# which puts a changed cell into the report's own item
.data_items <- function(rows, id, note = function(...) NULL) {
  lapply(.conv_rows(rows, note, id, "analysis_data", r_cols = c("where", "derive", "code", "then"),
                    list_cols = c("subjects_by", "add", "arrange", "keep", "distinct"),
                    rename = c(data_id = "id", population_id = "population")), .data_row_out)
}

# The arguments of plan_listing() the rows of a listing's sheets make (`lr`
# its listings row, `lc` its listing_cols rows): its columns, listing_col()
# calls, and the row's own; the bridge's (.conv_output()) and tflplanner's,
# which puts a changed cell into the listing's own item
.listing_args <- function(lr, lc, id, note = function(...) NULL) {
  cols <- .conv_rows(lc, note, id, "listing_cols", list_cols = "vars", drop = c("output_id", "note", "more"))
  # (a column's other arguments: its row's more, YAML)
  col_more <- if ("more" %in% names(lc)) lc$more else rep(NA_character_, NROW(lc))
  args <- list(cols = lapply(seq_along(cols), function(i)
    tfl_call("listing_col", c(cols[[i]], .sheet_more_in(col_more[i])))))
  if (!NROW(lr)) return(args)
  # (its note is the report's `note:`, kept: not one of the row's
  # arguments, so not said to be lost)
  lr1 <- lr[1L, , drop = FALSE]
  lr1$note <- NULL
  more <- .conv_rows(lr1, note, id, "listings",
                     drop = c("output_id", "note", "dataset", "data", "population_id", "where", "sort", "max_rows", "blank_row",
                              "content_more"))[[1L]]
  # (record: TRUE / FALSE, or the record column's name)
  if (!is.null(more$record)) more$record <- .listing_record_value(more$record)
  c(args, more)
}

# ... the rows of its analyses sheet as its analysis items, each with its
# condition rows and calls from their sheets
.analysis_items <- function(rows, conditions = NULL, ards = NULL, id, note = function(...) NULL) {
  out <- .conv_rows(rows, note, id, "analyses", r_cols = c("where", "args", "post", "code", "derive"),
                    list_cols = c("by", "strata", "variables", "statistics", "formats", "params"),
                    rename = c(analysis_id = "id", population_id = "population"))
  lapply(out, function(m) {
    # a denominator of numbers: a number, or a map by the by's values
    if (!is.null(m$denominator)) m$denominator <- .den_yaml(m$denominator)
    # (an object item's type after its id, as it is written, #1268)
    if (!is.null(m$type)) m <- m[c("id", "type", setdiff(names(m), c("id", "type")))]
    if (inherits(m$by, "tfl_unset")) m$by <- list()
    # an item's levels a map; its condition rows and calls from their sheets
    if (is.character(m$levels)) m$levels <- .levels_map(m$levels)
    cd <- .item_cond_rows(conditions, id, m$id, as.character(unlist(m$params)))
    if (!is.null(cd)) m$conditions <- .cond_rows_yaml(cd)
    ar <- .item_ards_rows(ards, id, m$id)
    if (!is.null(ar)) {
      m$ards <- lapply(ar, function(e) {
        for (k in intersect(c("by", "strata", "variables", "statistics"), names(e))) {
          e[[k]] <- as.list(.split_bar(e[[k]]))
        }
        e
      })
    }
    m
  })
}

# a page text cell as the sheets mean it, so the YAML says what the sheets
# say: a written \n a line break; a line's left / center / right cell
# quoted its text, spaces kept ("  Indented") (.ard_spec_value(type =
# "text")); a token's value keeps its quotes (.ard_spec_tokens())
.conv_text <- function(v, unquote = TRUE) {
  if (!is.character(v) || length(v) != 1L || is.na(v) || inherits(v, "tfl_r")) return(v)
  if (unquote) v <- .ard_spec_unquote(v)
  gsub("\\n", "\n", v, fixed = TRUE)
}

# A report's band rows read back (review 2026-12-06 C, M1): a row whose
# number is one the sheets give a fixed line of the report's style
# (.cfg_numbers(): `first` 1, 2, ...; `last` ending at 99) changes that line,
# under `first:` / `last:` by the line's own key; any other row is a body
# line.  The style is read from the study's copy of its series in `to`; a
# report whose style cannot be read keeps its rows as body lines.
.conv_page_blocks <- function(out, to, note = function(...) NULL) {
  page <- out$page
  if (!is.list(page) || !length(page) || is.null(.tpl_spec_of(out))) return(page)
  # (the bands with numbered rows: the ones the numbers are read for)
  rows <- Filter(function(b) {
    m <- page[[b]]
    is.list(m) && length(m) && !is.null(names(m)) && !any(names(m) %in% .page_blocks)
  }, intersect(names(page), .page_bands))
  if (!length(rows)) return(page)
  st <- structure(list(dir = to), class = "tfl_study_spec")
  cfg <- tryCatch(.report_fold_style(out, st)$set$page, error = function(e) e)
  if (inherits(cfg, "error") || !length(cfg)) {
    why <- if (inherits(cfg, "error")) conditionMessage(cfg) else "it has no page"
    for (b in rows) {
      note(out$id, b, NA, "line", paste0(
        "the report's style could not be read in the folder written to (", why, "): every ",
        "numbered row is kept as a body line, none as a change of the style's fixed lines"))
    }
    return(page)
  }
  # (the folder has no copy of the series: the fixed lines are numbered by
  # the installed series, which a study's copy may not match)
  if (!dir.exists(.study_path("series", to))) {
    note(out$id, rows[[1L]], NA, "line", paste0(
      "the folder written to has no copy of the series: the rows on the fixed lines' numbers ",
      "are read against the installed series' style (copy the series first to read them ",
      "against the study's own)"))
  }
  for (b in intersect(names(page), .page_bands)) {
    m <- page[[b]]
    if (!is.list(m) || !length(m) || is.null(names(m)) || any(names(m) %in% .page_blocks)) next
    cb <- tryCatch(.page_config_band(cfg[[b]], b, "the page configuration"), error = function(e) NULL)
    if (!length(cb)) next
    nums <- .cfg_numbers(cb)
    res <- list()
    for (ln in names(m)) {
      blk <- NULL
      for (bk in .page_blocks) {
        k <- match(ln, as.character(unlist(nums[[bk]])))
        if (!is.na(k)) {
          blk <- bk
          key <- names(nums[[bk]])[[k]]
          break
        }
      }
      if (is.null(blk)) {
        res[ln] <- list(m[[ln]])
      } else {
        cur <- res[[blk]] %||% list()
        cur[key] <- list(m[[ln]])
        res[[blk]] <- cur
      }
    }
    page[[b]] <- res
  }
  page
}

# the report half of one scope as `page:`: lines by number, tokens by name,
# the page and report rows as maps
.conv_page <- function(sp, id, scope, note) {
  if (is.null(sp)) return(list())
  page <- list()
  for (s in c("header", "footer", "titles", "footnotes")) {
    d <- scope(sp[[s]], id)
    if (is.null(d) || !nrow(d)) next
    m <- list()
    for (i in seq_len(nrow(d))) {
      line <- as.character(d$line[i])
      cells <- list()
      for (cn in intersect(c("left", "center", "right"), names(d))) {
        v <- .conv_text(.conv_cell(d[[cn]][i], cn, character(), character(), note, id, s, i))
        if (!is.null(v)) cells[[cn]] <- v
      }
      # (a line's own height, rtfreporter#125)
      h <- suppressWarnings(as.integer(d[["row_height_twips"]][i] %||% NA))
      if (length(h) && !is.na(h)) cells$row_height_twips <- h
      # a line of (none) in every cell: the line itself unset
      if (length(cells) && all(vapply(cells, inherits, NA, "tfl_unset"))) cells <- tfl_unset()
      m[[line]] <- cells
    }
    page[[s]] <- m
  }
  d <- scope(sp$tokens, id)
  if (!is.null(d) && nrow(d)) {
    m <- list()
    for (i in seq_len(nrow(d))) {
      v <- .conv_text(.conv_cell(d$value[i], "value", character(), character(), note, id, "tokens", i),
                      unquote = FALSE)
      # (a named row with no value is the token given as empty, `''`: the
      # sheets write a report's `''` as a blank cell, and taking it away is
      # taking its row away)
      if (is.null(v) && !is.na(d$name[i]) && nzchar(trimws(d$name[i]))) v <- ""
      if (!is.null(v)) m[[d$name[i]]] <- v
    }
    page$tokens <- m
  }
  for (s in c("page", "report")) {
    d <- scope(sp[[s]], id)
    if (is.null(d) || !nrow(d)) next
    rows <- .conv_rows(d[1L, , drop = FALSE], note, id, s,
                       drop = c("output_id", "note", "type", "template", "pattern", "extends", "file", "program"))
    for (k in names(rows[[1L]])) page <- .page_put(page, s, k, rows[[1L]][[k]], note, id)
  }
  page
}

# A report's `pattern` cell (`p`, `@<name>`): a page configuration of the
# sheets or a pattern file, an old form (canon 11-12 :380, Q-C), stopped at
# `where`
.conv_bare_pattern_stop <- function(p, where) {
  .old_form_stop("sheet_pattern", where, was = sprintf("the `pattern` cell %s", sQuote(p, FALSE)))
}

# The series a report with a blank `template` cell names (`<series>/standard_
# <kind>`): `series` (a name, nothing is written into its copy), else the one
# series the study `to` has copied (spec/series/<series>/series.yml); none
# copied and none named, or several copied and none named, stop
.conv_series <- function(to, series = NULL, fn = "tfl_yaml_from_sheets()") {
  if (!is.null(series)) {
    if (!is.character(series) || length(series) != 1L || is.na(series) || !nzchar(series)) {
      stop(fn, ": `series` is one series' name.", call. = FALSE)
    }
    return(series)
  }
  root <- .study_series_root(to)
  have <- if (dir.exists(root)) list.dirs(root, full.names = FALSE, recursive = FALSE) else character()
  have <- sort(have[file.exists(.series_spec_file(file.path(root, have)))])
  if (!length(have)) {
    stop(sprintf(paste0("%s: %s copies no series (spec/series/<series>/): name the series whose styles the ",
                        "reports name, `series = `, or copy one into the study with ",
                        "tflplanner::tfl_copy_templates() first."), fn, to), call. = FALSE)
  }
  if (length(have) > 1L) {
    stop(sprintf(paste0("%s: %s copies %d series (%s): name the series whose styles the reports name, ",
                        "`series = `."),
                 fn, to, length(have), paste(have, collapse = ", ")), call. = FALSE)
  }
  have
}

# A row with no `output_id` on the page and table sheets is a study-wide look
# row, which the sheets no longer hold (the sheets hold reports only): a look
# is edited per series, in that series' copy.  The report sheet's study row
# (`file`, `program`) is not a look.  `sp` the table sheets, `where` the caller
.conv_study_rows_stop <- function(sp, where) {
  if (is.null(sp)) return(invisible())
  look <- c(setdiff(names(.ard_spec_schema()), c("codelists", "digits", "report")),
            .ard_spec_pattern_sheets)
  has <- function(d, cols = NULL) {
    if (!is.data.frame(d) || !nrow(d) || is.null(d$output_id)) return(FALSE)
    r <- d[is.na(d$output_id) | !nzchar(d$output_id), setdiff(names(d), c("output_id", "note")),
           drop = FALSE]
    if (!is.null(cols)) r <- r[, intersect(names(r), cols), drop = FALSE]
    nrow(r) > 0L && any(vapply(r, function(v) any(!is.na(v) & nzchar(trimws(as.character(v)))), NA))
  }
  # (the tokens sheet's rows with no report are the study's own values, study.yml's;
  # the report sheet is checked below, by its own columns)
  bad <- Filter(function(s) has(sp[[s]]), setdiff(unique(look), c("tokens", "report")))
  # (the report sheet: its study row's `file` and `program` are the study's settings;
  # its `type`, `template`, `pattern` and `extends` cells name no look)
  if (is.data.frame(sp$report) &&
      has(sp$report, setdiff(names(sp$report), c("file", "program", "type", "template", "pattern",
                                                 "extends")))) bad <- c(bad, "report")
  if (length(bad)) {
    .old_form_stop("sheet_study_rows", where,
                   was = sprintf("a row with no `output_id` on the sheets %s (a study-wide look row)",
                                 paste(sQuote(bad, FALSE), collapse = ", ")))
  }
  invisible()
}

# The patterns of the sheets (the `@<name>` rows) that are page configurations:
# the ones with page rows (a header, footer, titles or footnotes line, a page
# or report column a configuration holds).  A pattern with none, the one empty
# row that names it, is no more than a name.
.sheets_config_names <- function(sp) {
  ids <- unique(unlist(lapply(.ard_spec_pattern_sheets, function(s) {
    d <- sp[[s]]
    if (is.null(d) || !nrow(d) || is.null(d$output_id)) return(character())
    oid <- d$output_id
    oid[!is.na(oid) & startsWith(oid, "@")]
  })))
  scope <- .conv_scope
  keep <- vapply(ids, function(p) {
    pg <- .conv_page(sp, p, scope, function(...) NULL)
    length(pg[intersect(names(pg), .page_config_keys)]) > 0L
  }, NA)
  substring(ids[keep], 2L)
}

# A YAML map with nothing in it, `{}`
.conv_empty_map <- stats::setNames(list(), character())

# The page and report sheets' columns as the rtfreporter functions' arguments
# they are (design: page: by function; S1's table, 2026-10-15): a column ->
# list(fn, arg, how)
.page_map <- list(
  page = c(
    paper_size = "rtf_page", orientation = "rtf_page", width_in = "rtf_page",
    height_in = "rtf_page", margin_top_in = "rtf_page", margin_bottom_in = "rtf_page",
    margin_left_in = "rtf_page", margin_right_in = "rtf_page",
    header_dist_in = "rtf_page", footer_dist_in = "rtf_page",
    font_size_half_points = "rtf_style", title_format = "rtf_style",
    footnote_format = "rtf_style", title_width = "rtf_style",
    footnote_width = "rtf_style", markup = "rtf_style"),
  report = c(
    auto_section = "rtf_tables.auto_section", section_align = "rtf_tables.section_label_align",
    auto_title = "rtf_tables.auto_title", title_align = "rtf_tables.title_label_align",
    title_font_size_half_points = "rtf_titles.font_size_half_points",
    footnote_font_size_half_points = "rtf_footnotes.font_size_half_points",
    watermark = "rtf_document.watermark",
    page_break = "rtf_tables.page_break", space_before = "rtf_tables.space_before",
    first_rows = "rtf_tables.first_rows", cont_title = "rtf_tables.cont_title"))

# a sheet cell "latin = X | east_asian = Y" as a map (YAML's), a cell
# without "=" as it is
.conv_slots <- function(v) {
  if (!is.character(v) || length(v) != 1L || !grepl("=", v, fixed = TRUE)) return(v)
  parts <- trimws(strsplit(v, "|", fixed = TRUE)[[1L]])
  kv <- strsplit(parts, "=", fixed = TRUE)
  stats::setNames(lapply(kv, function(x) trimws(paste(x[-1L], collapse = "="))),
                  vapply(kv, function(x) trimws(x[1L]), ""))
}

.page_put <- function(page, sheet, col, v, note, id) {
  # (the data's and the content's code are not the page's: .conv_output())
  if (identical(sheet, "report") && col %in% c("data_code", "content_code", "ard_object", "treatment", "population_label")) return(page)
  if (identical(sheet, "page") && identical(col, "page_more")) {
    # what no column says, as YAML (tfl_sheets_from_yaml()'s .page_more())
    more <- .calls_in(yaml::yaml.load(v, handlers = .yaml_handlers()))
    for (fn in names(more)) for (k in names(more[[fn]])) page[[fn]][[k]] <- more[[fn]][[k]]
    return(page)
  }
  if (identical(sheet, "page") && col %in% c("font", "font_lang")) {
    # one family, or one a script slot: "latin = X | east_asian = Y"
    v <- .conv_slots(v)
    if (identical(col, "font")) page$rtf_document$font_table <- list(list(name = v))
    else page$rtf_document$font_lang <- v
    return(page)
  }
  if (identical(sheet, "report") && col %in% c("page_header", "page_footer")) {
    if (identical(v, FALSE)) page[[if (col == "page_header") "header" else "footer"]] <- tfl_unset()
    return(page)
  }
  if (identical(sheet, "report") && col %in% c("figure_width_in", "figure_height_in")) {
    n <- suppressWarnings(as.numeric(v))
    arg <- if (col == "figure_width_in") "width_twips" else "height_twips"
    page$rtf_figures[[arg]] <- if (is.na(n)) v else as.integer(round(n * 1440))
    return(page)
  }
  m <- .page_map[[sheet]][col]
  if (is.na(m)) {
    # a column that is no rtfreporter argument (content_code, data_code,
    # ard_source): kept under report, said
    page$report[[col]] <- v
    note(id, sheet, 1, col, "kept under page.report (not an rtfreporter argument)", v)
    return(page)
  }
  fn <- sub("[.].*$", "", m)
  arg <- if (grepl(".", m, fixed = TRUE)) sub("^[^.]*[.]", "", m) else col
  page[[fn]][[arg]] <- v
  page
}

# (`refs = FALSE`: a reference's rows as they are, the values a program gets;
# `study_cl`, `note`: the study's lists, and the note a reference's rows
# edited get -- they are not read back, and are not dropped in silence)
.conv_codelists <- function(d, refs = TRUE, study_cl = NULL, note = NULL) {
  out <- list()
  for (v in unique(d$variable)) {
    r <- d[d$variable == v, , drop = FALSE]
    # (a reference to the study's list, its `list` cell: the reference as
    # written; its rows are the study's codes and labels, not read back)
    lc <- if (refs) .cl_list_cell(r)
    if (!is.null(lc)) {
      id <- if (is.null(r$output_id)) NA_character_ else r$output_id[1L]
      out[[v]] <- .cl_ref_from_cell(lc, sprintf("report %s, variable %s", id, v))
      want <- if (!is.null(study_cl) && !is.null(note)) {
        tryCatch(.cl_ref_rows(out[[v]], v, study_cl, id, "sheets"), error = function(e) NULL)
      }
      if (!is.null(want) && .cl_ref_rows_edited(r, want)) {
        note(id, "codelists", v, "list", paste0(
          "the rows of a reference to the study's list ", out[[v]]$list, " are the study's codes and ",
          "labels and are not read back (their edits are not kept); change the `list` cell or the ",
          "study's list (the study_codelists sheet)"), lc)
      }
      next
    }
    if (!is.null(r$order)) r <- r[order(suppressWarnings(as.numeric(r$order)), na.last = TRUE), , drop = FALSE]
    out[[v]] <- lapply(seq_len(nrow(r)), function(i) {
      m <- list(value = r$value[i])
      if (!is.na(r$label[i])) m$label <- r$label[i]
      if (!is.null(r$under) && !is.na(r$under[i]) && nzchar(r$under[i])) m$under <- r$under[i]
      c(m, .cl_display_cells(r, i))
    })
  }
  out
}

.conv_items <- function(items) {
  if (!is.list(items)) stop("content_fn() must return a list of tfl_item().", call. = FALSE)
  items
}


# Does a report's analysis set go on its data (`data`, the data map the
# sheets give back; `kind` the report's)?  When the data reads subjects'
# records (`source: dataset | code`; a figure's data is its data rows,
# spec 1-10, no map) and names no analysis data
# of its own (`data: <id>`: that data has the set, .data_population()); a
# table's is on its subjects rows, as the analysis_data sheet has it (A2-T)
.set_on_data <- function(kind, data) {
  if (!is.null(data) && !is.list(data)) return(FALSE)
  src <- data[["source"]]
  isTRUE(as.character(src)[1L] %in% c("dataset", "code")) && is.null(data[["data"]])
}

# A listing's rework steps (R statements on its records, `data <- data |>
# ...`) as its data row's `then` (spec 1-10: R piped onto the end of the
# data): each step's pipe after `data`, the steps joined by ` |>`.  A step
# `data <- f(data, ...)` is `f(...)`.  NULL when a step is no such
# statement (other R, or a step that is not R): no one pipe says them (other
# R: a row of its code after the records row, .conv_output())
.steps_as_then <- function(steps) {
  steps <- if (inherits(steps, "tfl_r")) list(steps) else steps
  if (!length(steps) || !all(vapply(steps, inherits, NA, "tfl_r"))) return(NULL)
  one <- function(s) {
    txt <- gsub("\r\n?", "\n", as.character(s))
    # (its comment lines are not R the row keeps)
    l <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
    txt <- paste(l[!grepl("^\\s*#", l)], collapse = "\n")
    ex <- tryCatch(parse(text = txt, keep.source = FALSE), error = function(e) NULL)
    if (length(ex) != 1L) return(NULL)
    e <- ex[[1L]]
    if (!is.call(e) || !identical(e[[1L]], as.name("<-")) || !identical(e[[2L]], as.name("data"))) {
      return(NULL)
    }
    rhs <- e[[3L]]
    m <- regmatches(txt, regexec("^\\s*data\\s*<-\\s*data\\s*\\|>\\s*(.*)$", txt))[[1L]]
    m2 <- regmatches(txt, regexec(paste0("^\\s*data\\s*<-\\s*([A-Za-z.][A-Za-z0-9._]*(::[A-Za-z.][A-Za-z0-9._]*)?)",
                                         "\\(\\s*data\\s*,\\s*(.*)$"), txt))[[1L]]
    cand <- if (length(m)) m[2L] else if (length(m2)) paste0(m2[2L], "(", m2[4L])
    if (is.null(cand)) return(NULL)
    back <- tryCatch(str2lang(paste0("data |> ", cand)), error = function(e) NULL)
    if (!identical(back, rhs)) return(NULL)
    cand
  }
  out <- lapply(steps, one)
  if (any(vapply(out, is.null, NA))) return(NULL)
  tfl_r(paste(unlist(out), collapse = " |>\n"))
}

# Steps that are all R text (statements on `data`)
.steps_all_r <- function(steps) {
  steps <- if (inherits(steps, "tfl_r")) list(steps) else steps
  length(steps) > 0L && all(vapply(steps, inherits, NA, "tfl_r"))
}

# one report's file (`template`: a report on the templates sheet, whose data
# the template makes: its set is the template's set argument, the templates
# sheet's `population` column, A2-T)
# The table sheets as the bridge checks them (tfl_table_spec()), kept for the
# sheets last given: a function of the sheets.  Sheets that do not hold are
# given as they are (the bridge stops on them, as before); the warnings and
# messages of the check are given again each time.
.conv_checked_spec <- function() {
  last <- NULL
  kept <- NULL
  conditions <- list()
  function(sp) {
    if (!is.list(sp) || inherits(sp, "tfl_table_spec")) return(sp)
    if (is.null(last) || !identical(last, sp)) {
      conditions <<- list()
      keep <- function(cnd) {
        conditions[[length(conditions) + 1L]] <<- cnd
        tryCatch(invokeRestart(if (inherits(cnd, "warning")) "muffleWarning" else "muffleMessage"),
                 error = function(e) NULL)
      }
      kept <<- tryCatch(withCallingHandlers(.as_spec(sp, "table", ".plan_content_from_sheets"),
                                            warning = keep, message = keep),
                        error = function(e) NULL)
      last <<- sp
    }
    # (sheets that do not hold: the bridge checks them itself, and says so)
    if (is.null(kept)) return(sp)
    .conditions_again(conditions)
    out <- kept
    attr(out, "study_codelists") <- attr(sp, "study_codelists")
    out
  }
}

.conv_output <- function(id, kind, entry, sp, ard, lf, fig, prow, scope, page_of, content_fn, note,
                         template = FALSE, series = .style_series_default) {
  rrow <- scope(sp$report, id)
  cell1 <- function(k) {
    v <- if (nrow(rrow) && !is.null(rrow[[k]])) rrow[[k]][1L]
    if (!is.null(v) && !is.na(v) && nzchar(trimws(v))) trimws(v)
  }
  # the report's template: its `template` cell, as written (the sheets
  # write it from the report, P10); blank, its kind's style of the study's
  # series.  The `pattern` cell (a page configuration of the sheets, a
  # pattern file) is an old form (canon 11-12 :380, Q-C)
  if (!is.null(cell1("pattern"))) .conv_bare_pattern_stop(cell1("pattern"), sprintf("report %s", sQuote(id)))
  # (a template report's name is the templates sheet's: no series is looked
  # for, review 2026-12-06 C, L2)
  tname <- cell1("template") %||% if (!isTRUE(template)) paste0(series, "/", .kind_style(kind))
  # (several templates, one cell by " | ", canon 12-08: one name kept)
  tname <- .tpl_sheet_name_in(tname, sprintf("report %s", sQuote(id)))
  # (the `extends` cell is an old form: a report names its template)
  if (nrow(rrow) && !is.null(rrow$extends) && !is.na(rrow$extends[1L]) && nzchar(trimws(rrow$extends[1L]))) {
    .old_form_stop("report_extends", sprintf("report %s", sQuote(id)))
  }
  data <- NULL
  # (a listing's records row, and the analysis data its sheet names)
  lrow <- list()
  lnamed <- NULL
  lcode <- NULL
  content <- list()
  codelists <- list()
  extra <- list()
  y <- if (kind == "figure" && !is.null(fig)) {
    if (is.character(fig)) .conv_read_fig(fig) else fig
  }
  # (a figure designer's settings: an old form)
  if (kind == "figure" && length(intersect(names(Filter(length, y %||% list())), c("plot", "plots", "compose")))) {
    .old_form_stop("fig_design_keys", paste0("tfl_yaml_from_sheets(): report ", id))
  }
  # (its statistics steps as analysis items that are objects, #1268)
  fig_items <- NULL
  # a figure written as items already (its design list's `content`, as
  # tfl_sheets_from_yaml() puts it, #689): read back as it was, its data
  # rows as written; a design list's steps are written as data rows and
  # analysis items (.fig_steps_as_rows(), #1268)
  if (kind == "figure" && !is.null(y) && is.null(y$layers) && is.list(y$content) && length(y$content) > 0L) {
    dd <- if (length(y$data) && all(vapply(y$data, function(s) is.list(s) && !is.null(s$step), NA))) {
      .fig_steps_as_rows(c(y$data, y$stats), entry$population)
    } else list(data = y$data)
    data <- if (length(dd$data)) dd$data
    fig_items <- dd$analysis
    content <- lapply(unname(y$content), .item_from_list)
    if (.conv_is_tpl_spec(y$template)) extra$template <- y$template
    for (k in c("ggplot2_version", "figure")) if (!is.null(y[[k]])) extra[[k]] <- y[[k]]
  } else if (kind == "figure" && !is.null(fig)) {
    # (a figure designer's design, its layers: an old form; its steps are
    # written as data rows and analysis items, #1268)
    if (length(y$layers)) .old_form_stop("fig_design", paste0("tfl_yaml_from_sheets(): report ", id))
    dd <- .fig_steps_as_rows(c(y$data, y$stats), entry$population)
    data <- if (length(dd$data)) dd$data
    fig_items <- dd$analysis
    if (.conv_is_tpl_spec(y$template)) extra$template <- y$template
    for (k in c("ggplot2_version", "figure")) if (!is.null(y[[k]])) extra[[k]] <- y[[k]]
  } else if (kind == "listing" && !is.null(lf)) {
    lr <- lf$listings[!is.na(lf$listings$output_id) & lf$listings$output_id == id, , drop = FALSE]
    lc <- lf$listing_cols[!is.na(lf$listing_cols$output_id) & lf$listing_cols$output_id == id, , drop = FALSE]
    # its records: a data row, which the listing prints (spec 9-3, SR0021):
    # the sheet's dataset, set, condition, order and rework steps (the
    # planner row's process_code, as its `then`); a sheet that names one of
    # the report's analysis data (`data`) prints that row
    data <- list(source = "dataset")
    lrow <- list()
    if (nrow(lr)) {
      cell <- function(k) if (k %in% names(lr) && !is.na(lr[[k]][1L])) lr[[k]][1L]
      named <- lnamed <- cell("data")
      lrow <- list(from = named %||% cell("dataset"))
      # (its analysis set on the row: canon 11-15, the set is the data's)
      if (!is.null(cell("population_id"))) lrow$population <- cell("population_id")
      if (!is.null(cell("where"))) {
        lrow$where <- tfl_r(gsub("\r\n?", "\n", cell("where")))
        note(id, "listings", 1, "where", "kept as R text (!r) on the listing's data row", cell("where"))
      }
      if (!is.null(cell("sort"))) lrow$arrange <- .conv_split(cell("sort"))
    }
    steps <- if (!is.null(prow) && nrow(prow) && !is.na(prow$process_code[1L])) .steps_from_cell(prow$process_code[1L])
    # rtfreporter's chain: plan_listing(listing_col(...), ..., type, sep ...)
    # |> plan_blanks(where = "records") |> plan_paginate_rows(max_rows)
    args <- .listing_args(lr, lc, id, note)
    blank_row <- NULL
    more_items <- list()
    if (nrow(lr)) {
      if (!is.na(lr$blank_row[1L]) && identical(lr$blank_row[1L], "TRUE")) blank_row <- TRUE
      # the items the columns cannot say (content_more, YAML): plan_listing()'s
      # other arguments joined to its own, the rest after the sheet's items
      if ("content_more" %in% names(lr)) more_items <- .sheet_more_in(lr$content_more[1L], items = TRUE)
      for (it in Filter(function(it) .card_is_head(it$fn, "listing"), more_items)) {
        args <- c(args, it$args[setdiff(names(it$args), names(args))])
      }
      more_items <- Filter(function(it) !.card_is_head(it$fn, "listing"), more_items)
      # (steps that are not all R: kept whole in content_more, not in process_code)
      st <- Filter(function(it) identical(it$fn, .more_steps_fn), more_items)
      if (length(st) && is.null(steps)) steps <- st[[1L]]$args$steps
      more_items <- Filter(function(it) !identical(it$fn, .more_steps_fn), more_items)
    }
    content <- list(tfl_item("plan_listing", args))
    # its font size (the report sheet's, on the style sheet): the plan's
    fs <- if (!is.null(sp$style) && nrow(sp$style) && "font_size_half_points" %in% names(sp$style)) {
      v <- sp$style$font_size_half_points[!is.na(sp$style$output_id) & sp$style$output_id == id]
      v[!is.na(v) & nzchar(v)]
    }
    if (length(fs)) content <- c(content, list(tfl_item("plan_style", list(font_size_half_points = as.integer(fs[1L])))))
    if (isTRUE(blank_row)) content <- c(content, list(tfl_item("plan_blanks", list(where = "records"))))
    if (nrow(lr) && !is.na(lr$max_rows[1L])) {
      content <- c(content, list(tfl_item("plan_paginate_rows", list(max_rows = as.integer(lr$max_rows[1L])))))
    }
    content <- c(content, more_items)
    # (the rework steps, one R pipe on its records: the row's `then`; R
    # that is no one pipe: a row of code after the records row, below; a
    # step that is not R: no row says it)
    if (length(steps)) {
      thn <- .steps_as_then(steps)
      if (!is.null(thn)) {
        lrow$then <- thn
        note(id, "_tflplanner", id, "process_code", "the listing's rework kept as R text (its data row's then)",
             prow$process_code[1L] %||% NA)
      } else if (.steps_all_r(steps)) {
        lcode <- if (inherits(steps, "tfl_r")) list(steps) else steps
        note(id, "_tflplanner", id, "process_code",
             "the listing's rework kept as R text (a data row of code after its records row)",
             prow$process_code[1L] %||% NA)
      } else {
        stop(sprintf(paste0("listing %s: its rework steps are not R: write them as R on its data rows: ",
                            "one pipe on its records as its data row's `then:`, other R ",
                            "as a row of `code:` after it."), sQuote(id, FALSE)), call. = FALSE)
      }
    }
  } else if (kind %in% c("figure", "listing")) {
    # a figure with no design (its data its data rows, spec 1-10), a listing
    # with no rows yet: nothing of a table's
    data <- if (kind == "listing") list(source = "dataset")
  } else {
    # the data stage of a table: the study ARD (`object`), then its steps
    # (the rework step of the sheets, R as it was)
    # (its name in the program: the report row's ard_object, else ard)
    obj <- if (nrow(rrow) && "ard_object" %in% names(rrow) && !is.na(rrow$ard_object[1L]) &&
                 nzchar(rrow$ard_object[1L])) rrow$ard_object[1L] else "ard"
    data <- list(source = "ard", object = obj)
    if (!is.null(prow) && nrow(prow) && !is.na(prow$process_code[1L])) {
      data$steps <- .steps_from_cell(prow$process_code[1L])
      note(id, "_tflplanner", id, "process_code", sprintf("the table's rework %s kept as R text (data.steps)",
           if (length(data$steps) > 1L) "steps" else "step"), prow$process_code[1L])
    }
    # (steps that are not all R: kept whole in the tables row's content_more)
    if (is.null(data$steps) && !is.null(sp) && "content_more" %in% names(sp$tables)) {
      st <- .steps_from_more(scope(sp$tables, id)$content_more)
      if (!is.null(st)) data$steps <- st
    }
    if (!is.null(sp)) {
      if (!is.null(content_fn)) {
        got <- content_fn(sp, id)
        for (x in attr(got, "content_more_said")) note(id, "tables", id, "content_more", x)
        content <- .conv_items(got)
        nz <- .conv_normalize_args(sp, ard, id, note)
        # (a normalize_ard() the sheets could not say, in content_more, is the
        # table's: not another from its hierarchical analysis as well; at
        # the head, where the derived one goes)
        is_nz <- vapply(content, function(it) .card_is_data_step(it$fn), NA)
        if (any(is_nz)) content <- c(content[is_nz], content[!is_nz])
        else if (length(nz)) content <- c(list(tfl_item("normalize_ard", nz)), content)
        # a records table (table_plan(value = ), its parts by plan_append()):
        # its data the planner row's dataset, not the ARD
        if (any(vapply(content, function(it) .card_is_head(it$fn, "table") && !is.null(it$args$value), NA)) &&
            !is.null(prow) && nrow(prow) && !is.na(prow$datasets[1L])) {
          data <- list(source = "dataset", dataset = .conv_split(prow$datasets[1L])[1L])
          if (!is.na(prow$population[1L])) data$population <- prow$population[1L]
          content <- Filter(function(it) !.card_is_data_step(it$fn), content)
        }
      }
      else if (any(vapply(c("tables", "variables", "cells", "digits", "layout", "columns", "style", "col_header", "cell_styles"),
                          function(s) nrow(scope(sp[[s]], id)) > 0L, NA))) {
        note(id, "table sheets", id, NA, "content: not converted -- no sheets-to-content bridge given (content_fn)")
      }
    }
  }
  # its code lists (a figure's ARD values too)
  if (!is.null(sp)) {
    cl <- scope(sp$codelists, id)
    if (!is.null(cl) && nrow(cl)) {
      codelists <- .conv_codelists(cl, study_cl = attr(sp, "study_codelists"), note = note)
    }
  }
  # the listing/figure workbook's figures row: the datasets a report written
  # by hand reads, and whether it reads its ARD (ard TRUE)
  fr <- lf$figures
  fr <- if (is.null(fr) || !nrow(fr)) NULL else fr[!is.na(fr$output_id) & fr$output_id == id, , drop = FALSE]
  if (!is.null(fr) && nrow(fr) && identical(kind, "figure") &&
      any(c("datasets", "ard") %in% names(fr) & !is.na(unlist(fr[1L, intersect(c("datasets", "ard"), names(fr))])))) {
    # (a figure's data is its data rows, spec 1-10: the figures row's
    # datasets and ard cells were its data map's, no longer written, #1268)
    note(id, "figures", id, "datasets", "not converted: a figure's data is its data rows")
  }
  if (!is.null(fr) && nrow(fr) && !identical(kind, "figure")) {
    if ("datasets" %in% names(fr) && !is.na(fr$datasets[1L]) && nzchar(trimws(fr$datasets[1L]))) {
      data$datasets <- as.list(.conv_split(fr$datasets[1L]))
    }
    if ("ard" %in% names(fr) && identical(toupper(trimws(fr$ard[1L] %||% "")), "TRUE")) data$ard <- TRUE
  }
  # the report's ARD analyses and their analysis data, whatever its kind (a
  # figure's hazard ratios too): its analysis: section, the ARD stage's
  ard_part <- NULL
  # the planner's analysis set goes on the report's data when the data reads
  # subjects' records (a listing's or a figure's, .set_on_data()); else it is
  # on the subjects rows, as the analysis_data sheet has it (a table's, A2-T:
  # never `common:`); a template report's is its template's argument (the
  # templates sheet's `population` column)
  # (a listing's: on its records row, below)
  pop_on_data <- !isTRUE(template) && !identical(kind, "listing") && .set_on_data(kind, data)
  # (a data of one of the report's analysis data has that data's set: on
  # its row, not on the data)
  pop_on_rows <- !isTRUE(template) && !identical(kind, "listing") && !pop_on_data &&
    (!is.list(data) || is.null(data[["data"]]))
  if (!is.null(ard)) {
    ob <- ard$objects
    if (!is.null(ob) && nrow(ob)) {
      ob <- ob[!is.na(ob$output_id) & ob$output_id == id, , drop = FALSE]
      if (nrow(ob)) ard_part$objects <- .conv_rows(ob, note, id, "objects", r_cols = "code",
                                                   rename = c(object_id = "id"))
    }
    ad <- ard$analysis_data
    if (!is.null(ad$output_id)) ad <- ad[!is.na(ad$output_id) & ad$output_id == id, , drop = FALSE]
    if (nrow(ad)) ard_part$analysis_data <- .data_items(ad, id, note)
    an <- ard$analyses[!is.na(ard$analyses$output_id) & ard$analyses$output_id == id, , drop = FALSE]
    if (nrow(an)) ard_part$analyses <- .analysis_items(an, ard$conditions, ard$ards, id, note)
  }
  # a figure's statistics steps: analysis items (objects) of its own
  if (length(fig_items)) ard_part$analyses <- c(ard_part$analyses, fig_items)
  if (identical(kind, "figure") && length(ard_part$analysis_data) && is.list(data) && is.null(names(data))) {
    # (the sheet's rows are the report's: a design's own rows -- of its
    # steps, or the subjects row of a design of none -- only when it has none)
    data <- NULL
  }
  # (a figure with no ARD analysis -- none, or only its objects' items --
  # has its rows as its `data:`, as it was written, #1268)
  if (identical(kind, "figure") && length(ard_part$analysis_data) && is.null(data) &&
      all(vapply(ard_part$analyses %||% list(), function(m) isTRUE(m$type %in% c("model", "value")), NA))) {
    data <- ard_part$analysis_data
    ard_part$analysis_data <- NULL
  }
  # a listing's records: its data row, the last (spec 9-3, SR0021), of id
  # <dataset in lower case>_sub; a sheet that names one of the report's
  # analysis data and says nothing more prints that row.  The planner's
  # set goes on the row when the sheet names none (as it went on the data)
  # Rework steps that are R but no one pipe: the records row (`<id
  # base>_base`, its order not on it) and after it a row of their code,
  # which the listing prints -- the records, the steps, then the order, as
  # a listing's program has them
  if (identical(kind, "listing") && length(lrow)) {
    rows <- ard_part$analysis_data %||% list()
    ids <- vapply(rows, function(a) as.character(a$id %||% ""), "")
    uniq <- function(base) {
      rid <- base
      k <- 1L
      while (rid %in% ids) {
        k <- k + 1L
        rid <- paste0(base, k)
      }
      ids <<- c(ids, rid)
      rid
    }
    if (!is.null(lnamed) && !length(setdiff(names(lrow), "from")) && is.null(lcode)) {
      data$data <- lnamed
    } else if (!is.null(lrow$from)) {
      stem <- if (!is.null(lnamed)) paste0(lnamed, "_lst") else paste0(tolower(lrow$from), "_sub")
      if (is.null(lnamed) && is.null(lrow$population) && !isTRUE(template) && !is.null(entry$population)) {
        lrow <- c(lrow[1L], list(population = entry$population), lrow[-1L])
      }
      if (is.null(lcode)) {
        rid <- uniq(stem)
        add <- list(c(list(id = rid), lrow))
      } else {
        bid <- uniq(paste0(lnamed %||% tolower(lrow$from), "_base"))
        rid <- uniq(stem)
        arr <- if (length(lrow$arrange)) .r_sort(paste(unlist(lrow$arrange), collapse = " | "))
        code <- c(paste("data <-", bid),
                  vapply(lcode, function(s) gsub("\r\n?", "\n", as.character(s)), ""),
                  if (is.null(arr)) "data" else paste0("data |>\n  ", arr))
        lrow$arrange <- NULL
        add <- list(c(list(id = bid), lrow), list(id = rid, from = bid, code = tfl_r(paste(code, collapse = "\n"))))
      }
      ard_part$analysis_data <- c(rows, add)
      data$data <- rid
    }
  }
  # a report whose data or content is its R code (the report row's
  # data_code / content_code): the data as code, the content as one !r
  if (nrow(rrow)) {
    dc <- if ("data_code" %in% names(rrow)) rrow$data_code[1L] else NA
    cc <- if ("content_code" %in% names(rrow)) rrow$content_code[1L] else NA
    if (!is.na(dc) && nzchar(trimws(dc)) && kind %in% c("figure", "listing")) {
      # (a figure's or a listing's data is its data rows, spec 1-10: no map
      # of code, #1268)
      stop(sprintf(paste0("%s %s: the report sheet's `data_code` is not read for a %s: its data must be ",
                          "a list of data rows, the R as a row's `then:` or `code:` on the ",
                          "analysis_data sheet."), kind, sQuote(id, FALSE), kind), call. = FALSE)
    }
    if (!is.na(dc) && nzchar(trimws(dc))) {
      # the data as code; what else the data stage says (a figure's steps)
      # is kept beside it, and said
      if (length(setdiff(names(data), "source"))) {
        note(id, "report", id, "data_code", "the data is its code; the data stage's other parts are kept beside it")
      }
      data$source <- "code"
      data$code <- tfl_r(gsub("\r\n?", "\n", dc))
    }
    if (!is.na(cc) && nzchar(trimws(cc))) {
      if (length(content)) note(id, "report", id, "content_code", "the content is its code: the layers made from the sheets are not used")
      content <- tfl_r(gsub("\r\n?", "\n", cc))
    }
  }
  # the report's note (free text): a table's tables row's, a listing's
  # listings row's, a figure's design list's
  note_of <- function(d) {
    if (is.null(d) || !"note" %in% names(d)) return(NULL)
    r <- d[!is.na(d$output_id) & d$output_id == id, , drop = FALSE]
    if (nrow(r) && !is.na(r$note[1L]) && nzchar(trimws(r$note[1L]))) r$note[1L]
  }
  tnote <- switch(kind,
                  listing = note_of(lf$listings),
                  figure = if (is.character(y$note) && length(y$note) == 1L && nzchar(y$note)) y$note,
                  note_of(sp$tables))
  # the report's analysis set (the planner's column): on its data when the
  # data reads subjects' records, a listing's or a figure's (canon 11-15:
  # the set is the data's; the data's own wins); a table's on its subjects
  # rows (A2-T)
  # (the planner's set -- the report's own, .planner_set(), or one typed
  # in the sheet -- on the rows tfl_set_report_set() writes it on
  # (.set_row_taker()); a planner set its rows do not carry -- another set
  # on them, or no subjects row -- is said, not written: the rows are what
  # the program reads, A2-T Q7)
  if (pop_on_rows && !is.null(entry$population)) {
    from <- .pop_from(ard$populations, entry$population)
    if (length(ard_part$analysis_data)) {
      takes <- .set_row_taker(ard_part$analysis_data, as.character(entry$population), from)
      ard_part$analysis_data <- lapply(ard_part$analysis_data, function(a) {
        if (takes(a)) a$population <- entry$population
        a
      })
    }
    rs <- .rows_carried_set(ard_part$analysis_data %||% list(), ard_part$analyses %||% list())
    if (!identical(rs, as.character(entry$population))) {
      note(id, "report", id, "population", sprintf(paste0(
        "the planner's analysis set %s is not the set its subjects rows carry (%s): the rows' is kept; ",
        "write %s on the analysis_data row that makes its subjects"), entry$population,
        if (is.na(rs)) "none" else rs, entry$population))
    }
  }
  if (pop_on_data) {
    if (is.null(data[["population"]]) && !is.null(entry$population)) {
      data <- c(data %||% list(), list(population = entry$population))
    }
  }
  # (the report's subjects definition has no set of its own: the report's,
  # which the sheets wrote on it, .rows_set() -- its data's, else `common`'s;
  # one rule both ways, so that a row follows the report's set)
  if (!is.null(ard_part$analysis_data)) {
    rset <- .rows_set(list(data = data))
    ard_part$analysis_data <- lapply(ard_part$analysis_data, .entry_pop_strip, rset,
                                    .pop_from(ard$populations, rset))
  }
  # (the report's rows of the tokens sheet are its top-level `tokens:`, not `page:`'s)
  pg <- page_of(id)
  tokens <- pg$tokens
  pg$tokens <- NULL
  # (an old report row's `population_label` cell is the report's
  # {OUTPUT_POPULATION}, spec 9-3; its `treatment` cell was read by no
  # program: the arm is the analyses' `by`)
  ppl <- if (nrow(rrow) && "population_label" %in% names(rrow)) rrow$population_label[1L]
  if (is.character(ppl) && !is.na(ppl) && nzchar(ppl) && is.null(tokens$OUTPUT_POPULATION)) {
    tokens$OUTPUT_POPULATION <- ppl
  }
  out <- .output_new(id, kind, label = entry$label %||% NA,
                     data = data, codelists = codelists, content = content,
                     page = pg, ard = ard_part, tokens = tokens %||% list(),
                     template = if (!is.null(tname)) list(name = tname))
  for (k in names(extra)) out[[k]] <- extra[[k]]
  if (!is.null(tnote)) out$note <- tnote
  out
}

# A figure design's `template:` that is a report's (`{name: <series>/<name>}`);
# a design's preset name (`template: mean_se`) is not one, so the report
# names its `template` cell's or its kind's style (plan 23 P10, P11)
# The rows of one sheet that belong to an output. A sheet the workbooks do not
# have (NULL) has no rows: a zero-row data frame, never NULL, so that
# `nrow(rows) && ...` is always a number (nrow(NULL) is NULL, and
# `NULL && x` stops with "invalid 'x' type in 'x && y'").
.conv_scope <- function(d, id) {
  if (!is.data.frame(d) || !nrow(d)) return(if (is.data.frame(d)) d[0, , drop = FALSE] else data.frame())
  d[!is.na(d$output_id) & d$output_id == id, , drop = FALSE]
}

.conv_is_tpl_spec <- function(t) is.list(t) && .tpl_is_file_name(t$name)

# -- the record of what was not converted -------------------------------------

.nc_new <- function() { e <- new.env(); e$rows <- list(); e }
.nc_frame <- function(nc) {
  if (!length(nc$rows)) {
    return(data.frame(output = character(), sheet = character(), row = character(),
                      column = character(), reason = character(), value = character(),
                      stringsAsFactors = FALSE))
  }
  do.call(rbind, nc$rows)
}

# the package's own bridge between the sheets and the layers, when it is
# there (NULL before it is)
.bridge_fn <- function(name) {
  get0(name, envir = topenv(environment()), mode = "function", inherits = FALSE)
}

# A table's normalize_ard() arguments, as tfl_normalize_code() reads them:
# its tables row (overall_label, stack, stack_sep, stack_nest) and its
# hierarchical analysis (hierarchy).  Nothing: the defaults' normalize_ard().
.conv_normalize_args <- function(sp, ard, id, note = function(...) NULL) {
  t <- sp$tables
  t <- if (is.null(t)) NULL else t[!is.na(t$output_id) & t$output_id == id, , drop = FALSE]
  val <- function(col) {
    if (is.null(t) || !nrow(t) || !col %in% names(t)) return(NULL)
    v <- t[[col]][1L]
    if (is.na(v) || !nzchar(trimws(v))) NULL else trimws(v)
  }
  out <- list()
  if (!is.null(ard)) {
    an <- ard$analyses
    an <- an[!is.na(an$output_id) & an$output_id == id &
               an$method %in% c("hierarchical", "cards::ard_stack_hierarchical",
                                "cards::ard_stack_hierarchical_count"), , drop = FALSE]
    if (nrow(an)) out$hierarchy <- .split_bar(an$variables[1L])
  }
  # no ARD definition to say it (an ARD made elsewhere): a table whose rows
  # are groups and whose label is a variable is a hierarchy -- its groups,
  # then the label's variable (rows `group1 = AEBODSYS`, label `label =
  # AEDECOD`: SOC / PT); said, to check
  has_ard <- !is.null(ard) && any(!is.na(ard$analyses$output_id) & ard$analyses$output_id == id)
  if (is.null(out$hierarchy) && !has_ard) {
    rows <- val("rows")
    lv <- val("label")
    grp <- character()
    if (!is.null(rows)) {
      for (p in trimws(strsplit(rows, "|", fixed = TRUE)[[1L]])) {
        kv <- trimws(strsplit(p, "=", fixed = TRUE)[[1L]])
        if (length(kv) == 2L && grepl("^group[0-9]+$", kv[1L])) grp[kv[1L]] <- kv[2L]
      }
    }
    lab_var <- if (!is.null(lv)) {
      kv <- trimws(strsplit(lv, "=", fixed = TRUE)[[1L]])
      v <- kv[length(kv)]
      if (length(kv) %in% 1:2 && grepl("^[A-Za-z][A-Za-z0-9_.]*$", v) && !v %in% c(".label", "NA")) v
    }
    if (length(grp) && !is.null(lab_var)) {
      grp <- grp[order(as.integer(sub("^group", "", names(grp))))]
      out$hierarchy <- unname(c(grp, lab_var))
      note(id, "tables", 1, "rows", paste0(
        "normalize_ard()'s hierarchy taken from the table's rows and label (no hierarchical ",
        "analysis in an ARD definition): check it"), paste(out$hierarchy, collapse = " | "))
    }
  }
  lab <- val("overall_label")
  if (!is.null(lab)) out$overall <- lab
  stk <- val("stack")
  if (!is.null(stk)) {
    g <- .ard_spec_stat_groups(stk, "stack", "layer", "subgroup = ALL, SEX, AGEGR1, AGEGR1 * SEX")
    out$stack <- lapply(g, function(v) {
      parts <- lapply(strsplit(v, "*", fixed = TRUE), trimws)
      if (all(lengths(parts) == 1L)) unlist(parts) else parts
    })
    sep <- val("stack_sep")
    if (!is.null(sep)) out$stack_sep <- .ard_spec_unquote(sep)
    if (identical(toupper(val("stack_nest") %||% ""), "TRUE")) out$stack_nest <- TRUE
  }
  out
}

# An old figure design (spec/figures/<id>.yml) read as the designer wrote and
# read it: YAML 1.1, so its yes / no are TRUE / FALSE
# (x_log: yes, na.rm: yes), unlike the new spec's reader
.conv_read_fig <- function(path) .yaml_read(path, handlers = list(r = tfl_r, unset = function(x) tfl_unset()))

# the data frames of a list of sheets with their text's CRLF / CR as LF
.conv_lf_sheets <- function(x) {
  if (is.null(x)) return(x)
  cls <- class(x)
  x <- lapply(unclass(x), function(d) {
    if (!is.data.frame(d)) return(d)
    for (j in seq_along(d)) if (is.character(d[[j]])) d[[j]] <- gsub("\r\n?", "\n", d[[j]])
    d
  })
  class(x) <- cls
  x
}

# The report sheet's table_font_size_half_points as the style sheet's
# font_size_half_points of the same report (or the study's row), where that
# is blank; the report column then blank
.conv_font_to_style <- function(sp) {
  r <- sp$report
  if (is.null(r) || !nrow(r) || !"table_font_size_half_points" %in% names(r)) return(sp)
  cls <- class(sp)
  st <- sp$style
  if (is.null(st)) st <- data.frame(output_id = character(), stringsAsFactors = FALSE)
  if (!"font_size_half_points" %in% names(st)) st$font_size_half_points <- rep(NA_character_, nrow(st))
  if (!"output_id" %in% names(st)) st$output_id <- rep(NA_character_, nrow(st))
  same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  for (i in seq_len(nrow(r))) {
    v <- r$table_font_size_half_points[i]
    if (is.na(v) || !nzchar(trimws(v))) next
    if (identical(r$type[i] %||% NA_character_, "figure")) next
    id <- r$output_id[i]
    if (!is.na(id) && !nzchar(id)) id <- NA_character_
    k <- which(same(st$output_id, id))
    if (!length(k)) {
      st[nrow(st) + 1L, ] <- NA
      k <- nrow(st)
      st$output_id[k] <- id
    }
    k <- k[1L]
    if (is.na(st$font_size_half_points[k]) || !nzchar(st$font_size_half_points[k])) {
      st$font_size_half_points[k] <- as.character(v)
    }
    r$table_font_size_half_points[i] <- NA_character_
  }
  sp$report <- r
  sp$style <- st
  class(sp) <- cls
  sp
}
