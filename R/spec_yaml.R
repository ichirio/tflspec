# The YAML spec (design: _archive/spec-format-redesign-2026-10-14.md).
#
# A study is study.yml and spec/: data.yml, defaults.yml,
# patterns/<name>.yml, toc.yml and outputs/<id>.yml -- one file a report.
# A report file is `data:` (what it reads), `content:` (an ordered list of
# layers, one item one call of the target package: a plan verb, a listing
# column, a ggplot2 piece) and `page:` (the rtfreporter document).  Every
# item's keys are the function's arguments, so a reader can check them.
#
# Stage 0 (shared with S1): the R objects and a reader / writer of one
# report file.  `extends` is read, not resolved yet (stage 1).

#' R objects of the YAML spec
#'
#' The values a spec may hold that are not plain data, and the pieces a
#' report is made of:
#'
#' * `tfl_r()`: a string of R code, written as the `!r` tag (`where: !r
#'   "p > 0.5"`); kept as it is and put into the program unquoted.  A
#'   condition in a language-neutral subset (column names, numbers,
#'   strings, `== != < <= > >=`, `& | !`, `%in% c(...)`, `is.na()`,
#'   parentheses) is written, and read, without the tag in a slot that
#'   takes only R (`plan_filter(where)`): a Python reader can parse it
#'   without R.  `!r` stays for the rest of R (`between()`), and is still
#'   read everywhere.
#' * `tfl_unset()`: the `!unset` tag -- a value a report sets to nothing,
#'   overriding its defaults (writing nothing leaves the default).  It is
#'   resolved when the defaults are layered; the generators never see one.
#' * `tfl_call()`: a nested call (`{fn: rtf_border, args: {top: single}}`),
#'   for an argument that is itself a constructor's result.
#' * `tfl_item()`: one layer of `content:` -- a function (`fn`), its
#'   arguments by name (`args`), and where it came from (`from`: `"own"`,
#'   `"defaults"` or `"pattern:<name>"`).
#' * `tfl_output()`: one report: `id`, `kind`, `label`,
#'   `data`, `codelists`, `content` (a list of `tfl_item`) and
#'   `page`.
#'
#' @param code One string of R code.
#' @param fn A function's name (`plan_cells`, `cards::ard_summary`,
#'   `rtf_border`).
#' @param args The arguments, a named list.
#' @param package The package `fn` is in, when its name does not say.
#' @param from Where an item came from: `"own"`, `"defaults"`,
#'   `"pattern:<name>"`, `"style:<name>"`, `"template:<name>"`, `"force"`
#'   (the study's rounding, `spec/options.yml` `rounding:`).
#' @param when A template report's own card only: the card's `when:`,
#'   placed when the template's param holds.  `"{x}"` or a named list of one
#'   (`list(x = value)`), as written; `tfl_template_resolve()` checks it.
#' @param id The report's id (letters, digits, `.`, `_`, `-`); the file is
#'   `spec/outputs/<id>.yml`.
#' @param kind `"table"` (the default), `"listing"` or `"figure"`: a kind
#'   of tflspec's `spec/kinds.yml`.
#' @param label The report's label (`NA`: none).
#' @param common Removed: a report has no `common:`; its set
#'   is the data's ([tfl_set_report_set()]), its set's label the report's
#'   `tokens = list(OUTPUT_POPULATION = )`.  Given, it stops.
#' @param population Removed: the set is the data's ([tfl_set_report_set()]).
#' @param tokens A named list of text (`list(OUTPUT_SECTION = "Demographics")`):
#'   the report's own tokens, written as its top-level `tokens:`.
#' @param ... Nothing is read here: an old report key (`extends`, `style`,
#'   `settings`, `layers`, `last_step` ...) stops with its old-form line, any
#'   other name stops "no argument".
#' @param data What the report reads, its step 1: a list of definitions
#'   (`id`, `from`, `subjects_in`, `where` ..., one dataset each; in a YAML file
#'   the report's flat `data:` list) in the report's built data (a records
#'   table that still has the map: a list, `source = "dataset"` and
#'   `dataset`).  A figure's data is its data rows only: its old
#'   map (`source = "code"` with `steps` ...) stops.  A listing's records are a definition
#'   (`list(id = "adae_sub", from = "ADAE", population = "SAF", where = ...,
#'   arrange = ...)`): it prints the last one.  Its old map (`source =
#'   "dataset"` with `dataset`, `population`, `where`, `sort` or `steps`)
#'   stops.
#' @param ard The report's part of the study ARD, made in the ARD stage
#'   before any report (a list: `analyses`, and `analysis_data` for a figure);
#'   `NULL` none.  A table's or listing's definitions are `data:` in a file.
#' @param codelists The report's code lists, by variable: each a list of
#'   `{value, label}` entries, or a reference to one of the study's lists,
#'   `list(list = "SEX")` or `list(list = "SEX", codes = list("M", "F"))`
#'   ([tfl_read_study_spec()]).
#' @param content The layers, a list of `tfl_item`.
#' @param page The document: `titles`, `footnotes`, `header`, `footer`
#'   (maps by line), `tokens`, and the `rtf_*` calls' arguments.
#' @param template The report's template, required:
#'   `list(name = , <argument> = ...)`, its name a series' definition
#'   (`"tflspec_v1/t_summary"`, `<series>/<name>`: a layout or a
#'   style; several definitions of one series as a vector, a page style
#'   and a look: `c("tflspec_v1/page_standard",
#'   "tflspec_v1/style_table")`) or another template's, its arguments beside the name (or
#'   as `args = list(...)`).  The report is the
#'   template's chain folded with the report's own `data`, `analysis`,
#'   `content` and `page` over it ([tfl_resolve_output()],
#'   [tfl_template_to_spec()]).  `NULL`: none, a report built in R that is
#'   not resolved against a study.  A report's old `extends =` and
#'   `style =` stop: its template names its style.  The template's source
#'   dataset (its argument that picks one of the study's datasets, `from`)
#'   is written with its default when not given, so the report says which
#'   dataset it reads.
#' @param study The study the report is for, whose copy of the template
#'   gives that default: a [tfl_read_study_spec()] or the study folder;
#'   `NULL`: the series folders ([tfl_series_dir()]).
#' @return `tfl_r()`: a string of class `tfl_r`; `tfl_unset()`: an object
#'   of class `tfl_unset`; the rest: lists of class `tfl_call`, `tfl_item`,
#'   `tfl_output`.
#' @examples
#' it <- tfl_item("plan_cells", list(continuous = list(n = "{N}")))
#' out <- tfl_output("T-1", "table", content = list(it),
#'                   template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table")))
#' out$content[[1]]$fn
#' @export
tfl_r <- function(code) {
  if (!is.character(code) || !length(code) || anyNA(code)) {
    stop("tfl_r(): `code` is a string of R.", call. = FALSE)
  }
  structure(paste(code, collapse = "
"), class = "tfl_r", tag = "!r")
}

#' @rdname tfl_r
#' @export
tfl_unset <- function() structure("", class = "tfl_unset", tag = "!unset")

#' @rdname tfl_r
#' @export
tfl_call <- function(fn, args = list(), package = NULL) {
  .check_fn(fn, "tfl_call()")
  .check_args(args, "tfl_call()")
  structure(list(fn = fn, package = package, args = args), class = "tfl_call")
}

#' @rdname tfl_r
#' @export
tfl_item <- function(fn, args = list(), from = "own", when = NULL) {
  .check_fn(fn, "tfl_item()")
  .check_args(args, "tfl_item()")
  if (!is.null(when) &&
      !((is.character(when) && length(when) == 1L && !is.na(when)) ||
        (is.list(when) && length(when) == 1L && !is.null(names(when)) && nzchar(names(when))))) {
    stop("tfl_item(): `when` is one text (\"{x}\") or a named list of one (list(x = value)).",
         call. = FALSE)
  }
  if (!is.character(from) || length(from) != 1L ||
      !(from %in% c("own", "defaults", "force") || startsWith(from, "pattern:") ||
        startsWith(from, "template:") || startsWith(from, "style:"))) {
    stop(paste0("tfl_item(): `from` is \"own\", \"defaults\", \"pattern:<name>\", ",
                "\"style:<name>\", \"template:<name>\" or \"force\"."), call. = FALSE)
  }
  # (a `~` argument is not written: R/spec_study.R .drop_null(), L463)
  it <- list(fn = fn, args = .drop_null(args), from = from)
  if (!is.null(when)) it$when <- when
  structure(it, class = "tfl_item")
}

#' @rdname tfl_r
#' @export
tfl_output <- function(id, kind = "table",
                       label = NA_character_, common = NULL,
                       data = NULL, codelists = list(),
                       content = list(), page = list(), ard = NULL, template,
                       population = NULL, tokens = list(), study = NULL, ...) {
  if (!is.character(id) || length(id) != 1L || is.na(id) ||
      !grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", id)) {
    stop("tfl_output(): `id` is letters, digits, '.', '_' or '-' (T-14-1-1).",
         call. = FALSE)
  }
  # (every report names its template, canon 12-01 :520; NULL only for a
  # content run that is no report: a template's own call, tfl_content_run())
  if (missing(template)) {
    stop(sprintf(paste0("tfl_output(): %s: `template` names the report's template, ",
                        "list(name = \"<series>/<template>\") (a report written as its own code: ",
                        "its kind's style, \"tflspec_v1/standard_<kind>\"); NULL for none."), id),
         call. = FALSE)
  }
  out <- .output_new(id, kind, label = label, common = common, data = data, codelists = codelists,
                     content = content, page = page, ard = ard, template = template,
                     population = population, tokens = tokens, ...)
  # (the source dataset always in the report, SR1286: not when a file is
  # read, .output_new() -- the report is then what its file says)
  if (is.list(out$template)) out$template <- .tpl_source_in(out$template, study)
  out
}

# A report's object as given: tfl_output() without the source dataset's
# default written (a report read from its file or from the sheets)
.output_new <- function(id, kind = "table", label = NA_character_, common = NULL,
                        data = NULL, codelists = list(), content = list(), page = list(),
                        ard = NULL, template = NULL, population = NULL, tokens = list(), ...) {
  if (!is.character(kind) || length(kind) != 1L || !kind %in% .kinds()) {
    near <- if (is.character(kind) && length(kind) == 1L) .near_name(kind, .kinds()) else NA_character_
    stop(sprintf("%s: `kind` is not one of %s%s.", if (is.character(id) && length(id) == 1L) id else "report",
                 paste(.kinds(), collapse = ", "),
                 if (!is.na(near)) sprintf(" (did you mean `%s`?)", near) else ""), call. = FALSE)
  }
  # (an argument that is no more: an old key of a report stops with its new
  # form, any other name says it is no argument)
  extra <- names(list(...))
  if (length(list(...)) && (is.null(extra) || !all(nzchar(extra)))) {
    stop("tfl_output(): the arguments after `tokens` are named.", call. = FALSE)
  }
  for (k in extra) {
    old <- .spec_keys_old[.spec_keys_old$part == "report" & .spec_keys_old$key == k, , drop = FALSE]
    if (nrow(old)) .old_form_stop(old$form[1L], paste0("tfl_output(): ", id))
    stop(sprintf("tfl_output(): no argument `%s`.", k), call. = FALSE)
  }
  if (!is.null(population)) .old_form_stop("population", paste0("tfl_output(): ", id))
  if (length(common)) .old_form_stop("report_common", paste0("tfl_output(): ", id))
  if (identical(kind, "listing") && .listing_map_old(data)) {
    .old_form_stop("listing_data_map", paste0("tfl_output(): ", id))
  }
  # (a figure's `data:` is its data rows, spec 1-10: its old map stops, #1268)
  if (identical(kind, "figure") && .figure_map_old(data)) {
    .old_form_stop("figure_data_map", paste0("tfl_output(): ", id))
  }
  if (!inherits(content, "tfl_r") &&
      (!is.list(content) || !all(vapply(content, inherits, NA, "tfl_item")))) {
    stop("tfl_output(): `content` is a list of tfl_item(), or one tfl_r() (the content as code).",
         call. = FALSE)
  }
  if (!is.null(template)) template <- .tpl_spec_in(template, paste0("tfl_output(): ", id))
  out <- structure(list(id = id, kind = kind,
                        label = .na_scalar(label),
                        ard = ard, data = data, codelists = codelists,
                        content = content, page = page),
                   class = "tfl_output")
  if (!is.null(template)) out$template <- template
  tokens <- .tokens_in(tokens, paste0("tfl_output(): ", id))
  if (length(tokens)) out$tokens <- tokens
  out
}

# A report's `kind:` as one of the kinds; any other value stops, naming the
# key, the value and (`who`) the report or its file
.kind_in <- function(kind, who) {
  ok <- .kinds()
  if (is.character(kind) && length(kind) == 1L && !is.na(kind) && kind %in% ok) return(kind)
  shown <- if (is.atomic(kind) && length(kind) == 1L && !is.na(kind)) {
    encodeString(as.character(kind), quote = "\"")
  } else "that value"
  stop(who, ": `kind:` is one of ", paste(ok, collapse = ", "), " (lower case); it is ", shown, ".",
       call. = FALSE)
}

# A report's `template:` as a tfl_output holds it: `list(name, args)`, the
# template's arguments one list (plan 23.1 item 4).  A file writes them
# directly under `template:`, beside `name:` (`yaml = TRUE`: as read from a
# file); its old forms stop -- a bare name (a figure design's preset, P11),
# `args:`, and step sections or parts that hold arguments
# (.tpl_yaml_old_args()).  In R, `list(name, args = list(...))` and the
# arguments directly beside `name` are the same.
.tpl_spec_in <- function(t, who, yaml = FALSE) {
  if (is.null(t)) return(NULL)
  if (is.character(t) && length(t) == 1L && !is.na(t)) {
    .old_form_stop("template_preset", who, was = sprintf("`template: %s`", t))
  }
  if (!is.list(t) || is.null(names(t)) || !"name" %in% names(t)) return(t)
  if (isTRUE(yaml)) .tpl_yaml_old_args(t, who)
  direct <- t[setdiff(names(t), c("name", "args"))]
  args <- c(as.list(t[["args"]] %||% list()), direct)
  .tpl_old_style_stop(args$style, who)
  # (several names, as a report file lists them: one, "<series>/<a>+<b>",
  # as tfl_read_output() keeps them)
  nm <- t$name
  if ((is.list(nm) || length(nm) > 1L) && !isTRUE(yaml)) nm <- .tpl_name_in(nm, paste0(who, ": template: name:"))
  out <- list(name = nm)
  if (length(args)) out$args <- args
  out
}

# A template's `style` that names one of the built-in looks tflspec shipped
# before the series (`tfl_standard`, `tfl_small`): an old form; the look is
# a style of the study's copy of the series now (spec 1-10-4, no alias)
.tpl_old_style_names <- c(
  tfl_standard = paste0("the series' standard look is the template's default style ",
                        "(standard: the copy's page_standard and the kind's look); remove `style`"),
  tfl_small = paste0("the small look is the series page style page_small of the study's copy ",
                     "(spec/series/<series>/templates/page_small.yml), with the kind's look; ",
                     "write `style: page_small+style_table`"))
.tpl_old_style_stop <- function(style, who) {
  if (!is.character(style) || length(style) != 1L || is.na(style) ||
      !style %in% names(.tpl_old_style_names)) return(invisible())
  .old_form_stop("template_style_name", who, was = sprintf("`style: %s`", style),
                 instead = .tpl_old_style_names[[style]])
}

# A file's `template:` written in an old form of its arguments: `args:` (a
# map), or a section -- a template file's step (`data:`, `analysis:`,
# `content:`, `page:`), a registry template's part (`analysis:`,
# `content:`) -- that is a map and not one of the template's parameters
.tpl_yaml_old_args <- function(t, who) {
  nm <- as.character(t$name %||% "")[1L]
  if (is.list(t[["args"]]) && !is.null(names(t[["args"]]))) .old_form_stop("template_args", who)
  secs <- if (.tpl_is_file_name(nm)) .arg_steps else unname(.tpl_part_keys)
  maps <- Filter(function(k) is.list(t[[k]]) && !is.null(names(t[[k]])) && !inherits(t[[k]], "tfl_r"),
                 intersect(secs, names(t)))
  if (!length(maps)) return(invisible())
  params <- if (.tpl_is_file_name(nm)) .tpl_file_params(nm)
  bad <- setdiff(maps, params)
  if (length(bad)) {
    .old_form_stop("template_steps", who,
                   was = sprintf("`template: %s:` holding arguments", bad[1L]))
  }
  invisible()
}

# A card's `id:` as one text (NA: none); any other value stops
.tpl_card_id <- function(id, where) {
  if (is.null(id)) return(NA_character_)
  v <- as.character(unlist(id))
  if (length(v) != 1L || is.na(v) || !nzchar(v)) {
    stop(where, ": a card's `id:` is one name.", call. = FALSE)
  }
  v
}

# A report's `tokens:` (and `tokens =`): a map NAME -> text, or none
.tokens_in <- function(tokens, who) {
  if (is.null(tokens) || !length(tokens)) return(list())
  tokens <- as.list(tokens)
  if (is.null(names(tokens)) || any(!nzchar(names(tokens)))) {
    stop(who, ": tokens: is a map ({NAME: text}).", call. = FALSE)
  }
  tokens
}

.check_fn <- function(fn, who) {
  if (!is.character(fn) || length(fn) != 1L || is.na(fn) || !nzchar(fn)) {
    stop(who, ": `fn` is a function's name.", call. = FALSE)
  }
}
.check_args <- function(args, who) {
  if (!is.list(args) || (length(args) && (is.null(names(args)) || any(!nzchar(names(args)))))) {
    stop(who, ": `args` is a named list.", call. = FALSE)
  }
}
.na_scalar <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1L]) || !nzchar(x[1L])) NA_character_ else as.character(x[1L])
}

#' @export
print.tfl_output <- function(x, ...) {
  cat("<tfl_output> ", x$id, " (", x$kind, ")",
      if (!is.na(x$label)) paste0(": ", x$label), "\n", sep = "")

  if (length(x$ard$analyses)) {
    cat("  analysis: ", paste(vapply(x$ard$analyses, function(a) a$id %||% "?", ""), collapse = ", "),
        "\n", sep = "")
  }
  if (!is.null(.tpl_spec_of(x))) cat("  template: ", x$template$name, "\n", sep = "")
  if (inherits(x$content, "tfl_r")) {
    cat("  content: (R code)\n")
  } else if (length(x$content)) {
    cat("  content:\n")
    for (it in x$content) {
      cat("    - ", it$fn, "(", paste(names(it$args), collapse = ", "), ")",
          if (it$from != "own") paste0("  # ", it$from),
          if (!is.null(it[["when"]])) paste0(" when: ", .when_text(it[["when"]])), "\n", sep = "")
    }
  }
  invisible(x)
}

#' @export
print.tfl_item <- function(x, ...) {
  cat("<tfl_item> ", x$fn, "(", paste(names(x$args), collapse = ", "), ")",
      if (x$from != "own") paste0("  # ", x$from),
      if (!is.null(x[["when"]])) paste0(" when: ", .when_text(x[["when"]])), "\n", sep = "")
  invisible(x)
}

# -- reading ----------------------------------------------------------------

#' Read and write a report's YAML file
#'
#' `tfl_read_output()` reads `spec/outputs/<id>.yml`: the `!r` and `!unset`
#' tags become [tfl_r()] and [tfl_unset()], a `{fn:, args:}` map a
#' [tfl_call()], and each item of `content:` (`- plan_cells: {...}`) a
#' [tfl_item()] with `from = "own"`.  A file whose top is `outputs:` holds
#' several reports (a family written in one go): a list of them comes
#' back, each with the file's `base:` merged under it as a plain list (the
#' layering with `defaults` is not done here).  `tfl_write_output()`
#' writes one report back in the same form.
#'
#' @section Several objects in one report:
#' One report (one RTF, one template) can hold several objects on its pages
#' Its content makes them, each named: object cards
#' (`- {name, from, calls}`: `from` the object it starts from -- `ard`, the
#' report's `data`, an object made above or a study dataset of
#' `spec/data.yml` -- and `calls` its items), or its own code
#' (`content: !r`) that leaves a named list in `content`.  Its
#' `page: layout:` places them, by name, in order, each row with
#' `rtfreporter::rtf_tables()`'s items: `object` (its name), `page_break`
#' (not written: a new page, `TRUE` as rtfreporter's; `false`: on under
#' the object before), `space_before`, `first_rows` (with
#' `page_break: false`), `cont_title`, `titles`, `footnotes` (the object's
#' own, as `page: titles:` writes them).  The report's `page: titles:` go
#' above the first object, its `page: footnotes:` below the last.  One
#' object may keep the fixed name `plan`; two or more are named.  No
#' `layout:`: the last object is placed (it is `plan`).  An object the
#' layout places that the content does not make, one placed twice, or one
#' that is not a table (a `table_plan`, a data frame, `rtftable` pages)
#' stops (class `tfl_page_layout`); a table made, not placed and not used
#' by another object is a note of `tfl_check_spec(build = TRUE)`.  Tables and
#' listings for now; figures in a layout come later (a figure placed
#' stops, class `tfl_page_layout_phase2`).  The old `contents:` key stops
#' with the form to write instead.  [tfl_run_output()] makes the RTF;
#' [tfl_content_run()] makes the objects.
#'
#' ```yaml
#' content:
#'   - {name: demog, from: ard, calls: [{normalize_ard: {}}, {table_plan: {cols: TRT01A}}]}
#'   - {name: severe, from: adae, calls: [!r 'dplyr::filter(AESEV == "SEVERE")']}
#'   - {name: ae_list, from: severe, calls: [{table_plan: {}}, {plan_paginate_rows: {max_rows: 20}}]}
#' page:
#'   layout:
#'     - {object: demog}
#'     - {object: ae_list, page_break: false, space_before: 1}
#' ```
#'
#' @param path The file.
#' @param x A `tfl_output`.
#' @return `tfl_read_output()`: a `tfl_output`, or a list of them.
#'   `tfl_write_output()`: `path`, invisibly.
#' @examples
#' f <- system.file("extdata", "spec-yaml", "outputs", "T-14-1-1.yml", package = "tflspec")
#' out <- tfl_read_output(f)
#' out$content[[1]]
#' @export
tfl_read_output <- function(path) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    stop("tfl_read_output(): no file ", path, call. = FALSE)
  }
  # (the file named in a value's message: .logical_strict(), .rounding_check())
  .spec_read$file <- path
  on.exit(.spec_read$file <- NULL, add = TRUE)
  y <- .yaml_read_file(path, handlers = .yaml_handlers())
  if (!is.list(y)) stop("tfl_read_output(): ", path, " is not a map.", call. = FALSE)
  .output_from_list(y, path)
}

# A tag with no value in flow style -- `{b: !unset}`, `[x, !unset]` -- is
# a Scanner error in the yaml package (it reads `!unset}` as the tag).
# A space is put after a bare `!unset` that a `}`, `,` or `]` follows
# directly.  Text in quotes, in a comment and in a block scalar (`|`, `>`)
# is left alone, and so is an `!r` value (a plain scalar to its end).
.yaml_flow_tags <- function(text) {
  if (!grepl("!unset[]},]", text)) return(text)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  starts <- c(" ", "[", "{", ",", ":", "-")
  quote <- ""
  block <- -1L
  for (i in seq_along(lines)) {
    ln <- lines[[i]]
    ind <- nchar(sub("^( *).*$", "\\1", ln))
    if (block >= 0L) {
      if (!nzchar(trimws(ln)) || ind > block) next
      block <- -1L
    }
    ch <- strsplit(ln, "")[[1L]]
    n <- length(ch)
    out <- character()
    j <- 1L
    while (j <= n) {
      c1 <- ch[[j]]
      if (nzchar(quote)) {
        if (quote == "\"" && c1 == "\\" && j < n) {
          out <- c(out, c1, ch[[j + 1L]])
          j <- j + 2L
          next
        }
        if (c1 == quote) quote <- ""
      } else if (c1 %in% c("\"", "'") && (j == 1L || ch[[j - 1L]] %in% starts)) {
        quote <- c1
      } else if (c1 == "#" && (j == 1L || ch[[j - 1L]] == " ")) {
        out <- c(out, ch[j:n])
        break
      } else if (c1 == "!" && (j == 1L || ch[[j - 1L]] %in% starts) &&
                 j + 6L <= n && paste(ch[j:(j + 5L)], collapse = "") == "!unset" &&
                 ch[[j + 6L]] %in% c("}", ",", "]")) {
        out <- c(out, "!unset ")
        j <- j + 6L
        next
      }
      out <- c(out, c1)
      j <- j + 1L
    }
    new <- paste(out, collapse = "")
    if (!nzchar(quote) && grepl("(^|[ :-])[|>][-+0-9]*[ ]*(#.*)?$", new)) block <- ind
    lines[[i]] <- new
  }
  paste(lines, collapse = "\n")
}

# yaml::read_yaml() with `.yaml_flow_tags()` applied to the file's text
.yaml_read_file <- function(path, handlers = list()) {
  txt <- paste(.read_utf8(path), collapse = "\n")
  # (in a pass over reports one at a time -- tfl_check_findings() -- a file
  # whose text is the same is not read again: R/check_findings.R)
  key <- if (isTRUE(.yaml_kept$on) && !length(handlers)) paste(path, rlang::hash(txt), .yaml_kept$opts)
  if (!is.null(key) && !is.null(.yaml_kept$values[[key]])) return(.yaml_kept$values[[key]][[1L]])
  .yaml_tags_check(txt, path)
  v <- .yaml_load(.yaml_flow_tags(txt), handlers, label = path,
                  template_text = function(p, top) .yaml_template_text(p, top, path))
  if (!is.null(key)) {
    if (length(.yaml_kept$values) > 3000L) .yaml_kept$values <- list()
    .yaml_kept$values[[key]] <- list(v)
  }
  v
}

# The files read in such a pass, by path, text and the `tflspec.*` options (a
# read depends on nothing else); it lives as long as the session, and is
# bounded
.yaml_kept <- new.env(parent = emptyenv())
.yaml_kept$on <- FALSE
.yaml_kept$opts <- ""
.yaml_kept$values <- list()

# -- numbers written without quotes -------------------------------------------
# YAML reads 14.10 as 14.1, 0123 as the octal 83 and 1.0 as 1.  A number
# stays a number (010 is 10, 1.10 is 1.1) where a number is meant, and is
# the text as written where text is meant: tokens, ids, labels, titles,
# footnotes, code list values and labels, study fields (`.yaml_text_slot()`)
# and a template argument of a text type (`.yaml_template_text()`).  The
# file is read once; only when it has a number whose text is not what R prints
# for it (a "lossy" one) it is read a second time, every number as its text,
# and the text takes the place of the number in those slots.  No mark stays
# on a value: what comes back is a number or a text.

# the number handlers: the number the text says, and a note when R would
# print it differently (so the file is read again)
.yaml_num_handlers <- function(text = FALSE, note = function() NULL) {
  one <- function(x) {
    x <- as.character(x)
    if (isTRUE(text)) return(x)
    v <- suppressWarnings(as.numeric(gsub("[_+]", "", x)))
    if (is.na(v)) return(x)
    if (v == round(v) && abs(v) <= .Machine$integer.max && !grepl("[.eE]", x)) v <- as.integer(v)
    if (!identical(as.character(v), sub("^[+]", "", x))) note()
    v
  }
  list(int = one, `int#oct` = one, `float#fix` = one, `float#exp` = one)
}

# the keys whose value is a condition (a map of variable and value in them)
.where_keys <- c("where", "subject_where", "blq")

# The reader of a YAML text.  An empty value (`{AESER: }`) is NULL like `~` and
# `null`, as everywhere, except inside the map of a condition (a `where`,
# SR1534): there it is read as a mark (.tfl_empty()), which the condition's
# function refuses with a sentence.  The marks are made by a `null` handler
# (it is given the text: "" for the empty one) and put back to NULL in one walk.
.yaml_load <- function(txt, handlers, label, template_text = NULL) {
  if (!"null" %in% names(handlers)) handlers <- c(handlers, list(null = .yaml_null_mark))
  .yaml_marks_clean(.yaml_load0(txt, handlers, label, template_text))
}

.yaml_null_mark <- function(x) if (identical(as.character(x), "")) .tfl_empty() else NULL

# NULL for every mark that does not stand in a condition's map: a map (or a
# list) inside a `where`, `subject_where` or `blq`, outside a template's
# definition of its params (`params:`, `columns:`: there `where:` is a
# declaration, its keys are words of the definition)
.yaml_marks_clean <- function(x, inside = FALSE, decl = FALSE) {
  if (inherits(x, "tfl_empty")) return(NULL)
  if (!is.list(x) || is.object(x)) return(x)
  nm <- names(x)
  for (i in seq_along(x)) {
    k <- if (is.null(nm)) "" else nm[[i]]
    d <- decl || k %in% c("params", "columns")
    child <- x[[i]]
    # (a mark in a map or list of a condition stays; a key's own empty value is none)
    if (inherits(child, "tfl_empty")) {
      x[i] <- list(if (inside && !d) child)
      next
    }
    x[i] <- list(.yaml_marks_clean(child, !d && (inside || k %in% .where_keys), d))
  }
  x
}

.yaml_load0 <- function(txt, handlers, label, template_text = NULL) {
  # (a quick look at the text first: a number R would print differently has a
  # leading zero or a zero after the point; a file with none is read as before)
  if (!grepl("(?<![[:alnum:]_.])(0[0-9]+|[0-9]+[.][0-9]*0|[0-9][0-9_]*_[0-9_]+)(?![[:alnum:]_.])",
             txt, perl = TRUE)) {
    return(yaml::yaml.load(txt, handlers = if (length(handlers)) handlers, error.label = label))
  }
  have <- names(handlers)
  lossy <- FALSE
  add <- .yaml_num_handlers(note = function() lossy <<- TRUE)
  handlers <- c(handlers, add[setdiff(names(add), have)])
  num <- yaml::yaml.load(txt, handlers = handlers, error.label = label)
  if (!lossy || !is.list(num)) return(num)
  handlers[names(add)] <- .yaml_num_handlers(text = TRUE)
  as_text <- tryCatch(yaml::yaml.load(txt, handlers = handlers, error.label = label),
                      error = function(e) NULL)
  if (!is.list(as_text)) return(num)
  .yaml_num_merge(num, as_text, character(), num, template_text)
}

# `num` with the text of `as_text` (the same file, numbers as text) in the
# slots that take text (a number that prints as written stays a number: the
# slot's own words, `x_angle: 0`), `path` the keys down to the value ("" for an item)
.yaml_num_merge <- function(num, as_text, path, top, template_text) {
  if (is.list(num)) {
    if (is.atomic(as_text) && length(as_text) == length(num)) as_text <- as.list(as_text)
    if (!is.list(as_text) || length(as_text) != length(num)) return(num)
    for (i in seq_along(num)) {
      k <- names(num)[i]
      v <- .yaml_num_merge(num[[i]], as_text[[i]], c(path, if (is.null(k)) "" else k), top, template_text)
      num[i] <- list(v)
    }
    return(num)
  }
  # (a value of a condition, `where: {SITEID: 001}`: a number that begins with
  # a zero is the text as written, any other number is a number, SR1533)
  if (is.numeric(num) && is.character(as_text) && length(as_text) == length(num) && !is.object(num) &&
      any(path %in% .where_keys) && any(grepl("^[-+]?0[0-9]+$", as_text))) {
    z <- grepl("^[-+]?0[0-9]+$", as_text)
    return(if (length(num) == 1L) as_text else if (all(z)) as_text else
      lapply(seq_along(num), function(i) if (z[[i]]) as_text[[i]] else num[[i]]))
  }
  if (is.numeric(num) && is.character(as_text) && length(as_text) == length(num) &&
      !is.object(num) && !identical(as.character(num), as_text) && (.yaml_text_slot(path) ||
                        (is.function(template_text) && isTRUE(template_text(path, top))))) {
    return(as_text)
  }
  num
}

# Is the value at `path` text, as written?  A report's `id` and `label`, the
# study's own fields, the `id`, `label`, `analysis_id` and `dataset` of a row
# of the SPEC's lists (toc.yml's reports, data.yml's, a report's data rows,
# analyses and content items), the tokens, a page's
# titles, footnotes, header and footer lines, a code list's value and label
# (and its codes, the short form's own list)
.yaml_text_slot <- function(path) {
  keys <- path[nzchar(path)]
  if (!length(keys)) return(FALSE)
  last <- keys[[length(keys)]]
  if (length(path) == 1L && last %in% c("id", "label", "name", "study_id", "title", "short_title",
                                       "compound", "phase", "description")) return(TRUE)
  # (the keys of a row of the SPEC's own lists; never an argument of a content
  # card or a page call: `plan_columns: {widths: {label: 3.0}}` names a column)
  if (length(path) == 3L && !nzchar(path[[2L]]) &&
      path[[1L]] %in% c("data", "analysis", "analyses", "populations", "datasets", "records",
                        "objects", "groups", "outputs", "content") &&
      last %in% c("id", "label", "any_label", "analysis_id", "dataset")) return(TRUE)
  # (a level of a group of data.yml: its name)
  if (length(path) == 5L && identical(path[c(1L, 3L, 5L)], c("groups", "levels", "level"))) return(TRUE)
  if ("tokens" %in% keys) return(TRUE)
  if (keys[[1L]] == "page" && any(keys %in% c("titles", "footnotes", "header", "footer")) &&
      !last %in% "row_height_twips") return(TRUE)
  # (the levels of a column written in a report: a level-order card's lists, an
  # analysis' `levels` and `groups`)
  if (any(keys[-1L] %in% .yaml_levels_cards()) && keys[[1L]] %in% c("content", "template")) return(TRUE)
  if (keys[[1L]] %in% c("analysis", "analyses") && any(keys[-1L] %in% c("levels", "groups"))) return(TRUE)
  # (a code list: the value and label of a row, the codes of `{list: , codes: }`, and
  # the short form's own list, `SITEID: [001, 002]`: the name's value or an item of it)
  i <- match("codelists", keys)
  !is.na(i) && (last %in% c("value", "label", "codes") || length(keys) == i + 1L)
}

# The cards whose arguments are a variable's values (the schema's `levels`
# editor: plan_levels)
.yaml_levels_cards <- function() {
  .once("yaml_levels_cards", list(), function() {
    s <- tryCatch(tfl_schema(), error = function(e) list())
    names(s)[vapply(s, function(e) is.list(e) && identical(e$dots$editor, "levels"), NA)]
  })
}

# Is the value at `path` a report's template argument of a text type (string,
# level, column, enum and lists of them, by the template's definition)?  An
# argument of another type, or of a template not found, keeps the number.
.yaml_template_text <- function(path, top, file) {
  if (length(path) < 2L || path[[1L]] != "template" || !nzchar(path[[2L]]) ||
      is.null(file) || !is.list(top$template)) return(FALSE)
  nm <- unlist(top$template$name)
  nm <- unique(unlist(strsplit(as.character(nm), "+", fixed = TRUE)))
  nm <- nm[grepl("/", nm, fixed = TRUE)]
  dir <- tryCatch(.study_dir_of_file(file), error = function(e) NULL)
  for (n in nm) {
    d <- tryCatch(tfl_arg_defs(template = n, study_dir = dir), error = function(e) NULL)
    if (is.data.frame(d) && path[[2L]] %in% d$name) {
      type <- d$type[match(path[[2L]], d$name)]
      return(is.character(type) && !is.na(type) &&
               grepl("^(string|level|column|enum\\[|list<(string|level|column)>)", type))
    }
  }
  FALSE
}

# The tags: !r, !unset; and YAML 1.1's implicit booleans (n, N, y, Y, yes,
# no, on, off) kept as the text they are -- a statistic is called n or N --
# so that only true / false become logical, as keys and as values
.yaml_handlers <- function() {
  keep <- function(x) {
    x <- as.character(x)
    if (tolower(x) %in% c("true", "false")) return(identical(tolower(x), "true"))
    x
  }
  list(r = function(x) tfl_r(as.character(x)),
       unset = .unset_tag,
       `bool#yes` = keep, `bool#no` = keep,
       seq = .yaml_seq)
}

# The `!unset` tag: tfl_unset(); written on a row's id, `!unset {id: x}`
# (a data or analysis row removed by id, .rows_over()), it keeps the id as
# its attribute "id"
.unset_tag <- function(x) {
  u <- tfl_unset()
  if (is.list(x) && identical(names(x), "id")) attr(u, "id") <- as.character(unlist(x$id))[1L]
  u
}

# `!unset` as written: `!unset ''` , and a row's `!unset {id: x}` with its id
# (the attribute "id", .unset_tag()), which the removal by id needs
.unset_out <- function(x) {
  id <- attr(x, "id")
  if (is.character(id) && length(id) == 1L && !is.na(id) && nzchar(id)) {
    structure(list(id = id), tag = "!unset")
  } else {
    structure("", tag = "!unset")
  }
}

# A sequence: the reader folds one of scalars into a vector (as the yaml
# package does), but one holding an !r, a call or a map stays a list, so
# that a guard's R keeps its class
.yaml_seq <- function(x) {
  if (!length(x)) return(list())
  keep <- any(vapply(x, function(e) inherits(e, c("tfl_r", "tfl_call", "tfl_unset")) || is.list(e), NA))
  if (keep) return(x)
  if (all(vapply(x, function(e) is.atomic(e) && length(e) == 1L, NA)) &&
      length(unique(vapply(x, function(e) class(e)[1L], ""))) == 1L) return(unlist(x))
  x
}

# A report's `analysis:` in the model's form, `{analyses: [...]}`.  The
# file writes it as a template does, the list of the report's analyses
# (spec SR0120); the map of only `analyses:` is an old form (tflspec#1156).
# A map with the step's other parts (a figure's `analysis_data:`, a
# listing's `data:`) is read: those parts have no place in the list yet
# (DP-2).  A row may be `!unset {id: x}`, which removes the template's row x
# (spec 5-7-2, .rows_over()).  Any other value stops: a list that is not of
# maps was dropped before, with no word
.analysis_list_in <- function(an, who) {
  if (.is_map(an) && identical(names(an), "analyses")) .old_form_stop("analysis_map", who)
  if (is.null(an) || .is_map(an) || (is.list(an) && !length(an))) return(an)
  row_ok <- function(r) .is_map(r) || (.tpl_is_unset(r) && !is.na(.tpl_unset_id(r)))
  if (is.list(an) && is.null(names(an)) && all(vapply(an, row_ok, NA))) {
    return(list(analyses = an))
  }
  stop(who, ": `analysis:` is the list of the report's analyses, each a map ",
       "(`analysis: [{id: AGE, method: continuous, data: adsl_sub, variables: [AGE]}]`).",
       call. = FALSE)
}

# the plain list of a report file as a tfl_output
.output_from_list <- function(y, path = "", template = TRUE, study_dir = .study_dir_of_file(path)) {
  # (several templates, canon 12-08: one name kept, "<series>/<a>+<b>")
  if (is.list(y[["template"]]) && !is.null(y[["template"]][["name"]])) {
    y$template$name <- .tpl_name_in(y$template$name, paste0(
      "tfl_read_output(): ", if (nzchar(path)) basename(path) else y$id %||% "?"))
  }
  # (an old name of the bundled series' templates, canon 12-14: spec SR1191)
  .tpl_old_name_check(if (is.list(y[["template"]])) y[["template"]][["name"]] else y[["template"]],
                      paste0("tfl_read_output(): ", if (nzchar(path)) basename(path) else y$id %||% "?"),
                      study_dir)
  # (a file's `analysis:` list; a resolved report, built in the model's
  # form by tfl_template_resolve(), keeps its map: `template = FALSE`)
  if (!is.null(y[["analysis"]]) && template) {
    y[["analysis"]] <- .analysis_list_in(y[["analysis"]], paste0(
      "tfl_read_output(): ", if (nzchar(path)) basename(path) else y$id %||% "?"))
  }
  # (the keys a report takes: R/spec_keys.R; every one it does not take, an
  # old form among them, in one stop naming its file)
  .spec_keys_raise(.output_key_problems(y, if (nzchar(path)) basename(path) else
    sprintf("report %s", y$id %||% "?")))
  # (the file's form, spec SR0011: written, it is checked as a part file's is
  # -- older or newer than this tflspec's stops; the report does not hold it)
  if (!is.null(y[["spec_version"]])) {
    .spec_part_version(y[["spec_version"]], if (nzchar(path)) basename(path) else
      sprintf("report %s", y$id %||% "?"))
    y[["spec_version"]] <- NULL
  }
  .rows_id_check(y, if (nzchar(path)) basename(path) else sprintf("report %s", y$id %||% "?"))
  need <- c("id", "kind")
  miss <- need[!need %in% names(y)]
  if (length(miss)) {
    stop("tfl_read_output(): ", path, " lacks ", paste(miss, collapse = ", "), ".",
         call. = FALSE)
  }
  if (!is.character(y$id) || length(y$id) != 1L || is.na(y$id)) {
    stop("tfl_read_output(): ", if (nzchar(path)) basename(path) else "a report", ": `id:` is a text; write it in quotes (id: \"",
         paste(format(unlist(y$id)), collapse = ""), "\").", call. = FALSE)
  }
  who <- paste0("tfl_read_output(): ", y$id)
  .kind_in(y$kind, paste0("tfl_read_output(): ", if (nzchar(path)) basename(path) else y$id))
  # (every report file names its template; a resolved report, the fold's
  # result, names none: `template = FALSE`)
  if (template && is.null(y[["template"]])) .report_no_template_stop(list(id = y$id, kind = y$kind), "tfl_read_output()")
  # (the report named in a value's message: .r_tag_stop())
  old_id <- .spec_read$id
  .spec_read$id <- y$id
  on.exit(.spec_read$id <- old_id, add = TRUE)
  if (!is.null(y[["common"]])) .old_form_stop("report_common", who)
  y <- .data_list_in(y, who)
  # the ARD's analyses are the report's analysis: section (2026-10-15), not data:'s
  old <- intersect(c("analysis_data", "analyses"), names(y$data))
  if (length(old)) {
    stop("tfl_read_output(): ", y$id, "'s data: has ", paste(old, collapse = " and "),
         "; a report's ARD analyses are its analysis: section (analysis: {analysis_data, analyses}).",
         call. = FALSE)
  }
  # ([[ ]]: `$content` would take a key that starts with it)
  content <- if (inherits(y[["content"]], "tfl_r")) y[["content"]] else
    lapply(y[["content"]] %||% list(), .item_from_list)
  # (`when:` on a card reads the template's params: a template report's only;
  # a report SPEC report's template is its kind's style, `<series>/standard_<kind>`)
  code_spec <- !.is_tpl_spec(y$template) || .tpl_is_style_name(y$template$name, study_dir)
  if (is.list(content) && code_spec) {
    for (i in seq_along(content)) {
      if (inherits(content[[i]], "tfl_item") && !is.null(content[[i]][["when"]])) {
        stop(y$id, ": card ", i, " (", content[[i]]$fn, "): `when:` is for a template report's own ",
             "cards (it reads the template's params).", call. = FALSE)
      }
    }
  }
  # (a table's verb twice: one call, R/plan_repeats.R; a report SPEC file's own
  # cards of a verb that does not stack stop -- a report SPEC report's template
  # is its kind's style, `<series>/standard_<kind>`)
  if (y$kind %in% .kind_tabular()) {
    own_file <- if (nzchar(path) && code_spec) path
    # (a resolved report, the fold's: its repeats are the layers' override)
    content <- .plan_merge_repeats(content, y$id, own_file, quiet = !template, own = template)
  }
  out <- .output_new(
    id = y$id, kind = y$kind, label = y$label,
    template = .tpl_spec_in(.calls_in(y$template), who, yaml = TRUE),
    ard = if (!is.null(y[["analysis"]])) .calls_in(y[["analysis"]]),
    data = .data_steps_in(.calls_in(y$data)), codelists = .codelists_norm(y$codelists, y$id),
    content = content, page = .calls_in(y$page %||% list()),
    tokens = .calls_in(y[["tokens"]] %||% list()))
  for (k in setdiff(names(y), c(.output_yaml_keys, "template"))) out[[k]] <- .calls_in(y[[k]])
  out
}

# The keys a report's maps are read for, a list a kind: an analysis: map, an
# ARD analysis item (the analyses sheet's columns, `id` for analysis_id,
# and what a YAML item has besides) and a data: line (the analysis_data
# sheet's, `id` for data_id).  The values of args, codelists and content
# cards are free and not listed.
.yaml_known_keys <- list(
  analysis_part = c("analyses", "objects", "data", "analysis_data"),
  analysis = c("id", setdiff(.ard_spec_sheets$analyses, c("output_id", "analysis_id")),
               "population", "conditions", "ards", "analysis_ids", "ref", "note",
               # the item's R name (default `.ard_<id>`) and its input (the pipe)
               "name", "from"),
  data = c("id", setdiff(.ard_spec_sheets$analysis_data, c("output_id", "data_id")),
           "population", "subjects_in", "arrange", "note")
)

# The keys of an analysis row that reach its method's call as arguments:
# .analysis_node() writes `by`, `variables`, `strata` and `denominator`
# (and `data`, the first argument) into the call itself.
.ard_row_keys_passed <- c("by", "variables", "strata", "denominator", "data")

# The keys of an analysis row that tflspec reads itself and never passes to
# its method's function as an argument (#1103): every key the row is read
# for (.yaml_known_keys$analysis) but those it passes.  The writer reads
# `conditions` (.item_conditions(): a run each), `post` (.post_steps()),
# `missing_row` and `missing_label` (.item_missing()), `statistics`
# (keep_stats / the keyword's `statistic`), `overall` (the same call again
# without `by`), `formats` (the format step, fmt_fun), `optional`
# (`variables` made `any_of()`), and the row's bookkeeping (`label`,
# `where`, `parent`, ...).  A series function's argument of such a name is
# never given by the row; tfl_series_read() stops on it.  One definition
# of the set, so that it cannot drift from the keys the row is read for
# (a key a row is newly read for is reserved until it is passed).
.ard_row_keys_own <- setdiff(.yaml_known_keys$analysis, .ard_row_keys_passed)

# The analysis set of a report's data (a listing's, a records part's): the
# data's own `population` (canon 11-15: the set lives on the data), else the
# one set its data rows carry (`rows`, the report's: .rows_carried_set(), A2-T)
# (NA when none) -- one rule, the sheets' and the YAML's alike (A2 Q7).  A
# data that reads one of the report's analysis data (`data: <id>`) has that
# data's set (.adata_pop(): its own, else that of the subjects it keeps,
# else the nearest above it), never one written beside it (.data_both());
# its rows -- here and for the set they carry -- as the ARD program reads
# them (a subjects row with no set has the set its data map says,
# .rows_set() / .entry_pop_inject())
.data_population <- function(data, o, rows = .data_rows(o)) {
  id <- .na_scalar(if (is.list(data)) unlist(data[["data"]]))
  if (!is.na(id)) {
    rows <- lapply(.data_rows(o), .entry_pop_inject, .rows_set(o))
    return(.rows_adata_pop(rows, id))
  }
  if (!is.null(data[["population"]])) return(data[["population"]])
  rs <- .rows_carried_set(lapply(rows, .entry_pop_inject, .rows_set(o)), o[["ard"]][["analyses"]])
  rs
}

# The set a report's subjects rows that name none take (.entry_pop_inject()),
# as the ARD program reads them: the set the report says beside its rows --
# its data map's `population:` (a figure's, a listing's); a map that reads
# one of the report's analysis data (`data: <id>`) has that data's set,
# which comes from the rows themselves: none here.  Never the set the rows carry (.rows_carried_set(), which
# .report_set() reads): a row of no set is not given its neighbour's
# (A2-T).  One rule for every path that writes the rows out (the sheets,
# the workbook) and reads them back (NA when none)
.rows_set <- function(o) {
  d <- o[["data"]]
  map <- if (is.list(d) && !is.null(names(d))) d
  if (!is.na(.na_scalar(unlist(map[["data"]])))) return(NA_character_)
  p <- .na_scalar(unlist(map[["population"]]))
  p
}

# The sheets' population column of a report (the planner's: the TOC's line
# and the report's set in one cell; `tp` its TOC line's set, `tpl` its
# template SPEC): the report's set as its data says it (.report_set()).  A
# report whose set lives on its data (a listing's, a figure's:
# .set_on_data()) takes this column back onto its data map, so there it is
# the set the map says (.rows_set(): a set its subjects rows carry stays on
# them, written once).  The TOC's line only when the report carries that
# set already: the sheets add no set to a report of any kind (a table's
# column goes on its rows, which would then count another set's subjects;
# the sheets warn, tfl_check_spec() says it before).  NA when none
.planner_set <- function(o, tp, tpl = NULL) {
  d <- o[["data"]]
  on_data <- is.null(tpl) && .set_on_data(o[["kind"]], if (is.list(d) && !is.null(names(d))) d)
  rs <- if (on_data) .rows_set(o) else .report_set(o)
  if (!is.na(rs)) return(rs)
  tp <- .na_scalar(unlist(tp))
  if (identical(.report_set(o), tp)) tp else NA_character_
}

# The report's analysis set as its data says it (A2-T, R/report_set.R),
# one reader for every report, as written or resolved: a template report's
# set argument (.tpl_set_arg()), else what its data says beside it
# (.tpl_set_beside()), else the set its own row over the template's
# subjects row carries (.tpl_set_rows_set(); a resolved report's row as
# the template filled it), else the template's own default
# (.tpl_set_default(), canon 11-15 (1)); any other report's data map's set,
# else its rows' (.data_population(); NA when none).  The sheets'
# population column, the page's set line and the checks read it alike;
# `study_dir`, a study whose template copies it reads
.report_set <- function(o, study_dir = NULL) {
  ts <- tryCatch(.tpl_spec_of(o), error = function(e) NULL)
  sp <- if (!is.null(ts)) .tpl_set_param(ts$name, study_dir) else NA_character_
  if (!is.na(sp)) {
    g <- .tpl_set_given(o, study_dir)
    return(if (!is.na(g)) g else .tpl_set_default(ts$name, sp, study_dir))
  }
  d <- o[["data"]]
  .na_scalar(unlist(.data_population(if (is.list(d) && !is.null(names(d))) d, o)))
}

# A report's data rows, each a list (its definitions): its `data:` list and
# its ARD's `analysis_data` -- never the keys of a data map (`source`,
# `steps` ...), which are no rows
.data_rows <- function(o) {
  d <- o[["data"]]
  rows <- c(if (is.list(d) && length(d) && is.null(names(d))) d,
            if (is.list(o[["ard"]][["analysis_data"]])) o[["ard"]][["analysis_data"]])
  Filter(is.list, rows)
}

# The data row a listing prints (its data map's `data`, spec 9-3: its
# records are that row -- `from`, `where`, `arrange` ...); NULL when none
.listing_row <- function(o) {
  d <- o[["data"]]
  id <- .na_scalar(if (is.list(d) && !is.null(names(d))) unlist(d[["data"]]))
  if (is.na(id)) return(NULL)
  for (r in rev(.data_rows(o))) if (identical(.na_scalar(unlist(r[["id"]])), id)) return(r)
  NULL
}

# A listing's printed row as the listing sheets' columns say records: its
# dataset (`from`), set, condition, order (`arrange`) and rework (its `then`,
# one step on `data`) -- what the program of a listing of the sheets reads
# (tfl_listing_code()), so a row of these keys makes the program it made
# before it was a row (spec 9-3: its id `<dataset in lower case>_sub`).
# NULL for a row that says more (its subjects from another row, added
# columns ...), reads another row or has another id: the program reads it
# as the analysis data it is (`data`)
.listing_row_keys <- c("id", "from", "population", "where", "arrange", "then")
.listing_map_of <- function(o) {
  if (!identical(o[["kind"]], "listing")) return(NULL)
  r <- .listing_row(o)
  if (is.null(r) || !all(names(r) %in% .listing_row_keys)) return(NULL)
  from <- .na_scalar(unlist(r[["from"]]))
  ids <- vapply(.data_rows(o), function(a) .na_scalar(unlist(a[["id"]])), "")
  if (is.na(from) || from %in% ids) return(NULL)
  # (the row's id the one the sheets' converter gives it, so the sheets
  # make the same row again; a row of another id is printed as the
  # analysis data it is)
  if (!identical(.na_scalar(unlist(r[["id"]])), paste0(tolower(from), "_sub"))) return(NULL)
  thn <- .na_scalar(unlist(r[["then"]]))
  # (the sheets' rework runs before their order; a row arranges before its
  # `then` (tflspec#1383 F): a row of both is the analysis data it is)
  if (!is.na(thn) && length(unlist(r[["arrange"]]))) return(NULL)
  Filter(Negate(is.null), list(
    source = "dataset", dataset = from, population = r[["population"]], where = r[["where"]],
    sort = r[["arrange"]],
    steps = if (!is.na(thn)) list(tfl_r(paste0("data <- data |>\n  ", thn)))))
}

# .adata_pop() of the data `id` among a report's data rows as the file says
# them (`id`, `from`, `population`, `subjects_in`)
.rows_adata_pop <- function(rows, id) {
  col <- function(k) vapply(rows, function(a) .na_scalar(unlist(a[[k]])), "")
  ad <- data.frame(data_id = col("id"), from = col("from"), population_id = col("population"),
                   subjects_in = col("subjects_in"), stringsAsFactors = FALSE)
  .adata_pop(ad, id)
}

# A data that reads one of the report's analysis data (`data`) takes its
# dataset and its analysis set from it: the keys written beside it as well
# (`keys`: the dataset's, the set's), character(0) when none.  One rule: an
# analysis's and a listing's rows (R/ard_adata.R, R/listing_spec.R), the AI's
# listing check (tflplanner's R/ai_listing.R) and tfl_check_spec() (.check_set_rows())
.data_both <- function(data, dataset, population, keys = c("dataset", "population")) {
  given <- function(v) !is.na(.na_scalar(unlist(v)))
  if (!given(data)) return(character())
  keys[c(given(dataset), given(population))]
}
.data_both_text <- function(keys) {
  sprintf("reads its `data` or a %s; not both (the analysis data has them)",
          paste0("`", keys, "`", collapse = " and "))
}

# The ids of a study's analysis sets (`data`: its data.yml as read):
# character(0) when data.yml names none; NULL when the study has no data
# catalog (no data.yml, or an empty one): its sets are not known, and no set
# is checked against them (.pop_unknown_text())
.study_set_ids <- function(data) {
  if (!length(data)) return(NULL)
  ids <- vapply(data[["populations"]] %||% list(), function(p) .na_scalar(unlist(p[["id"]])), "")
  ids[!is.na(ids)]
}

# A set that is none of the study's analysis sets (`pops`: the ids of
# data.yml `populations:`, character(0) when it names none; NULL when the
# study is not known): the line that says so, NULL when it is one or when
# none is written.  A set is always one of the study's (canon 11-15 (2): a
# set is registered in data.yml, a report picks it), so a study that names
# none has none to pick.  The AI's checks and tfl_check_spec()
# (.check_set_rows()) alike
.pop_unknown_text <- function(x, pops) {
  v <- as.character(unlist(x))
  v <- v[!is.na(v) & nzchar(v)]
  if (is.null(pops) || !length(v) || all(v %in% pops)) return(NULL)
  sprintf("%s is not an analysis set of spec/data.yml (%s)",
          paste(sQuote(setdiff(v, pops), FALSE), collapse = ", "),
          if (length(pops)) paste(pops, collapse = ", ") else
            "it names none: register the set under `populations:`")
}

# The report's subjects definition (`from: ADSL`, or from the dataset its
# analysis set is defined on: data.yml `populations:`; no `subjects_in`, no code)
# has no `population` of its own: the set its data map says is its set.  Written out in the sheets (the ARD's definition); a definition that
# names its own set (a denominator of another set) keeps it.  A definition of
# a record-level dataset takes its subjects from `subjects_in:`, not from here
.entry_is_subjects <- function(a, from = .subject_data()) {
  is.list(a) && is.null(a$subjects_in) && is.null(a$code) &&
    toupper(as.character(a$from %||% "")) %in% from
}
# The datasets a subjects definition reads: ADSL, and the dataset of the
# set `pop` in the study's populations (a list of maps, or the sheet)
.pop_from <- function(pops, pop) {
  ds <- character()
  if (is.data.frame(pops)) pops <- lapply(seq_len(nrow(pops)), function(i) as.list(pops[i, , drop = FALSE]))
  for (p in pops) {
    if (is.list(p) && identical(as.character(p$id %||% p$population_id), as.character(pop))) {
      ds <- as.character(p$dataset)
    }
  }
  unique(toupper(c(.subject_data(), stats::na.omit(ds))))
}
.entry_pop_inject <- function(a, pop, from = .subject_data()) {
  if (length(pop) == 1L && !is.na(pop) && is.null(a$population) && .entry_is_subjects(a, from)) a$population <- pop
  a
}
# ... and the file's form, where it is the report's set, says nothing of it
.entry_pop_strip <- function(a, pop, from = .subject_data()) {
  if (length(pop) == 1L && !is.na(pop) && identical(as.character(a$population), pop) &&
      .entry_is_subjects(a, from)) a$population <- NULL
  a
}

# A definition's `derive:` written as a map (`{AGEGR2: <R>}`) is its pieces
# `name = expression`, as the one text of `|`-separated pieces says them
.derive_map_in <- function(e) {
  v <- if (is.list(e)) e[["derive"]]
  if (is.list(v) && length(v) && !is.null(names(v)) && !inherits(v, "tfl_r")) {
    e[["derive"]] <- paste(sprintf("%s = %s", names(v), vapply(v, as.character, "")), collapse = " | ")
  }
  e
}

# A table's or listing's `data:` as the file says it (the flat list of
# definitions) in the model: the definitions are the ARD's `analysis_data`,
# a listing printing the last one.  The old places stop: `analysis: analysis_data:`,
# and a table's `data: {source: ard}` map (a table reads its ARD, said nowhere)
.data_list_in <- function(y, who) {
  if (!y$kind %in% .kind_tabular()) return(y)
  # (a listing's records are its `data:` rows, spec 9-3 (SR0021): its old
  # map stops, at `data:` or under `analysis: data:`)
  if (identical(y$kind, "listing") &&
      (.listing_map_old(y[["data"]]) || .listing_map_old(y[["analysis"]]$data))) {
    .old_form_stop("listing_data_map", who)
  }
  ad0 <- y[["analysis"]]$analysis_data
  if (is.list(ad0) && length(names(ad0)) && .data_map_is_rework(ad0) && identical(y$kind, "table")) {
    stop(who, ": ", .rework_old_line, call. = FALSE)
  }
  if (!is.null(y[["analysis"]]$analysis_data)) {
    stop(who, ": `analysis: analysis_data:` moved to `data:`: the report's flat `data:` list ",
         "of definitions (`data: [{id: adsl_sub, from: ADSL}, ...]`); `analysis:` keeps `analyses:` only.",
         call. = FALSE)
  }
  # (DP-2: place pending, see S1)  The map form that has no place beside the
  # list: a listing's map that names a row other than the last is written
  # under `analysis: data:` (its where / sort stopped above: its rows say
  # them); a table's rework steps are the content's `rework:` item.  Both
  # come into the model's `data` map here, and leave it in .output_to_list()
  m <- y[["analysis"]]$data
  if (is.list(m) && length(names(m))) {
    if (identical(y$kind, "table") && .data_map_is_rework(m)) stop(who, ": ", .rework_old_line, call. = FALSE)
    y[["analysis"]]$data <- NULL
    y[["place_map"]] <- m
  }
  if (identical(y$kind, "table")) {
    rw <- .rework_item_take(y[["content"]])
    if (!is.null(rw)) {
      y[["content"]] <- rw$content
      if (!is.null(y[["place_map"]])) stop(who, ": a table's data map and its `content: rework:` are both written.", call. = FALSE)
      y[["place_map"]] <- rw$map
    }
  }
  d <- y[["data"]]
  if (is.null(d) || !length(d)) {
    if (!is.null(y[["place_map"]])) y[["data"]] <- y[["place_map"]]
    y[["place_map"]] <- NULL
    return(y)
  }
  if (is.null(names(d))) {
    if (!all(vapply(d, function(r) is.list(r) || inherits(r, "tfl_unset"), NA))) {
      stop(who, ": `data:` is a list of definitions (`id`, `from`, ...) or, for a listing, ",
           "a map of its records.", call. = FALSE)
    }
    for (r in d) {
      # (`!unset {id: x}`: a template's row the report takes away, .rows_over())
      if (inherits(r, "tfl_unset")) next
      if (!is.null(r[["label"]])) {
        stop(who, ": data row `", as.character(r[["id"]] %||% "?"), "`: `label:` is no longer a key ",
             "of a data row (the id names it; write a YAML comment if you want a note).",
             call. = FALSE)
      }
    }
    y[["data"]] <- y[["place_map"]]
    y[["place_map"]] <- NULL
    d <- lapply(d, .data_row_in)
    y[["analysis"]] <- c(list(analysis_data = d), y[["analysis"]][setdiff(names(y[["analysis"]]), "analysis_data")])
    if (identical(y$kind, "listing") && is.null(y[["data"]])) {
      rows <- d[vapply(d, is.list, NA)]
      y[["data"]] <- list(source = "dataset", data = as.character(rows[[length(rows)]]$id %||% ""))
    }
    return(y)
  }
  if (!is.null(y[["place_map"]])) {
    stop(who, ": a table's `data:` is a map and its `content: rework:` is written too.", call. = FALSE)
  }
  if (identical(y$kind, "table") && .data_map_is_rework(d)) stop(who, ": ", .rework_old_line, call. = FALSE)
  if (identical(y$kind, "table") && .data_map_bare_ard(d)) {
    stop(who, ": `data: {source: ard}` stops: a table reads its ARD, write nothing; the report's ",
         "datasets are the flat `data:` list of definitions.", call. = FALSE)
  }
  y
}

# (DP-2: place pending, see S1)  A table's rework steps, `{source: ard, object,
# steps}`, are the file's `content: rework:` item (the first of the list);
# the model keeps them as the report's `data` map
.rework_old_line <- "a table's rework steps: write them under `content: rework:`."

# A listing's old data map (spec 9-3, SR0021): a map that says its records
# itself -- `dataset`, `population`, `where`, `sort` or `steps` -- where the
# records are now a `data:` row.  The model's own map, `{source: dataset,
# data: <id>}` (the row it prints), is no old form
# A figure's old data map (spec 1-10, SR0111/SR0112; #1268): `data:` written
# as a map (`{source: code, steps: [...]}`, `{source: ard}`), not as rows
.figure_map_old <- function(m) {
  is.list(m) && !inherits(m, c("tfl_r", "tfl_unset")) && length(names(m)) > 0L &&
    any(nzchar(names(m)))
}
.listing_map_keys_old <- c("dataset", "population", "where", "sort", "steps")
.listing_map_old <- function(m) {
  is.list(m) && !inherits(m, c("tfl_r", "tfl_unset")) && length(names(m)) > 0L &&
    any(.listing_map_keys_old %in% names(m))
}
.data_map_is_rework <- function(m) {
  is.list(m) && !(as.character(m$source %||% "ard") %in% c("dataset", "code")) &&
    (!is.null(m$steps) || !identical(as.character(m$object %||% "ard"), "ard"))
}
# the `rework:` item of a content list: its map, and the content without it
.rework_item_take <- function(content) {
  if (inherits(content, "tfl_r") || !is.list(content) || !length(content)) return(NULL)
  is_rw <- vapply(content, function(el) is.list(el) && identical(names(el), "rework"), NA)
  if (!any(is_rw)) return(NULL)
  list(map = content[[which(is_rw)[1L]]]$rework, content = content[!is_rw])
}

# `{source: ard}` (or `{source: ard, object: ard}`): the map that says nothing
.data_map_bare_ard <- function(d) {
  is.list(d) && identical(as.character(d$source %||% ""), "ard") &&
    all(names(d) %in% c("source", "object")) && identical(as.character(d$object %||% "ard"), "ard")
}

# A content object in the map form: `- {name: km, from: fit, calls: [items]}`.
# Its keys are within name / from / calls and it holds `calls`, or it holds
# nothing but those keys.  An ordinary item (`- plan_x: {..}`, a function's
# name as its one key) is never one.
.obj_map_keys <- c("name", "from", "calls")

.is_obj_map <- function(el) {
  is.list(el) && !inherits(el, "tfl_r") && length(el) > 0L && !is.null(names(el)) &&
    all(nzchar(names(el))) &&
    ("calls" %in% names(el) || all(names(el) %in% .obj_map_keys))
}

# the content object (a tfl_plot of form "map"); the checks at reading
.obj_map_from_list <- function(el) {
  bad <- setdiff(names(el), .obj_map_keys)
  if (length(bad)) {
    stop("A content object has the keys ", paste(.obj_map_keys, collapse = ", "), ": `",
         bad[1L], "` is not one of them.", call. = FALSE)
  }
  nm <- el[["name"]]
  what <- if (is.character(nm) && length(nm) == 1L) paste0("The content object `", nm, "`")
          else "A content object"
  calls <- el[["calls"]]
  if (!is.list(calls) || !length(calls) || !is.null(names(calls)) ||
      !all(vapply(calls, function(a) is.list(a) || inherits(a, "tfl_r"), NA))) {
    stop(what, " needs `calls:`, a sequence of items (not empty).", call. = FALSE)
  }
  if (is.null(nm)) {
    stop("a content object needs `name:` (one without a name is not supported yet).", call. = FALSE)
  }
  from <- el[["from"]]
  if (!is.null(from) && !(is.character(from) && length(from) == 1L && !is.na(from) && nzchar(from))) {
    stop(what, ": `from:` is one object's name.", call. = FALSE)
  }
  tfl_plot(nm, lapply(calls, .item_from_list), input = from, form = "map")
}

# `- plan_cells: {...}` (a map of one key) as a tfl_item
.item_from_list <- function(el) {
  # a figure's item that is R (`- !r p + annotate(...)`)
  if (inherits(el, "tfl_r")) return(tfl_item(".r", list(code = el), "own"))
  # a content object: `{name, from, calls}`
  if (.is_obj_map(el)) return(.obj_map_from_list(el))
  # the old `{fn:, args:, from:}` map of an item stops (canon 11-10 :378);
  # an item already read (a tfl_item) is taken as it is, below
  if (is.list(el) && !inherits(el, "tfl_item") && "fn" %in% names(el) &&
      all(names(el) %in% c("fn", "args", "from"))) {
    fn <- if (is.character(el[["fn"]]) && length(el[["fn"]]) == 1L) el[["fn"]] else "<fn>"
    .old_form_stop("item_fn_map", .spec_read_file(),
                   was = sprintf("a content item written as a map `{fn: %s, args: {...}}`", fn),
                   instead = sprintf("write it `- %s: {<args>}`", fn))
  }
  # a report's own card with `when:` beside its function (a template report's;
  # R/tpl_when.R): the function's item, the condition as written
  if (is.list(el) && !inherits(el, "tfl_item") && !is.null(names(el)) &&
      any(.card_reserved %in% names(el))) {
    sp <- .card_split(el, sprintf("%s: a content item", .spec_read_file()))
    if (!is.null(sp)) {
      # (`- fn: !unset` with `id: x`: the report takes away its template
      # chain's card of id x, canon 11-10 :390, R/tpl_chain.R .cards_over())
      if (.tpl_is_unset(sp$card[[1L]])) {
        out <- tfl_item(names(sp$card), list())
        out$unset <- TRUE
        id <- .tpl_card_id(sp$reserved[["id"]], .spec_read_file())
        if (!is.na(id)) out$id <- id
        return(out)
      }
      it <- .item_from_list(sp$card)
      if (!inherits(it, "tfl_item")) {
        stop(.spec_read_file(), ": `when:` and `id:` are for a card that is one function ",
             "(`- fn: {args}`).", call. = FALSE)
      }
      out <- tfl_item(it$fn, it$args, it$from, when = sp$reserved[["when"]])
      # (a report's card with `id:` replaces its template's card of that id,
      # P6, R/tpl_chain.R .cards_over())
      id <- .tpl_card_id(sp$reserved[["id"]], .spec_read_file())
      if (!is.na(id)) out$id <- id
      return(out)
    }
  }
  if (is.list(el) && length(el) == 1L && !is.null(names(el)) && nzchar(names(el))) {
    args <- el[[1L]]
    if (is.null(args)) args <- list()
    # a figure's last item by its old name stops (canon 11-29: `rtfplot`, by
    # rtfplot()'s names; R/spec_old_forms.R)
    if (identical(.schema_fn_name(names(el)), "tfl_image")) {
      .fig_tfl_image_stop(.spec_read_file(), args)
    }
    # a figure's named plot: `- km: [items]`, a sequence of items
    if (is.list(args) && length(args) && is.null(names(args)) &&
        all(vapply(args, function(a) is.list(a) || inherits(a, "tfl_r"), NA))) {
      return(tfl_plot(names(el), lapply(args, .item_from_list)))
    }
    if (!is.list(args)) {
      stop("A content item is `- fn: {args}`; `", names(el), "` has a value that is not a map.",
           call. = FALSE)
    }
    # a part (another plan's rows under the table's): its own data and items
    if (identical(.schema_fn_name(names(el)), .spec_part$fn)) {
      return(tfl_item(names(el), .part_in(args), "own"))
    }
    # (R whose `!r` tag was lost stops: R/spec_r_tags.R)
    args <- .r_tag_check(names(el), .neutral_in(names(el), .calls_in(args)))
    return(tfl_item(names(el), .rounding_check(names(el), .logical_strict(names(el), args)), "own"))
  }
  if (inherits(el, "tfl_item")) {
    args <- .r_tag_check(el$fn, .neutral_in(el$fn, .calls_in(el$args %||% list())))
    return(tfl_item(el$fn, args, el$from %||% "own", when = el[["when"]]))
  }
  stop("A content item is `- fn: {args}`.", call. = FALSE)
}

# The file being read, for the message of a value that is not allowed
.spec_read <- new.env(parent = emptyenv())

.spec_read_file <- function() .spec_read$file %||% "the SPEC"

# plan_digits()'s rounding is spelled as one of its values ("sas", "r"): a
# value in another case ("SAS") stops, naming the values
.rounding_check <- function(fn, args) {
  if (identical(.schema_fn_name(fn), "plan_digits") && !is.null(args$rounding) &&
      !inherits(args$rounding, c("tfl_r", "tfl_unset"))) {
    .check_rounding(args$rounding, paste0(.spec_read_file(), ": plan_digits rounding"))
  }
  args
}

# A field that takes true or false (a `logical` in the schema) holds a
# logical.  `yes` / `no` (what the yaml package itself writes for TRUE /
# FALSE) become TRUE / FALSE there; any other text stops, naming the file,
# the field and the value.  (Elsewhere `yes` / `no` stay text.)
.logical_strict <- function(fn, args) {
  ent <- tryCatch(tfl_schema(fn), error = function(e) NULL)
  if (is.null(ent)) return(args)
  for (a in names(args)) {
    ty <- .schema_arg_type(ent, a)
    if (!is.null(ty)) args[a] <- list(.logical_check(args[[a]], ty, a))
  }
  args
}

.logical_check <- function(v, ty, a) {
  if (inherits(v, c("tfl_r", "tfl_call", "tfl_unset"))) return(v)
  # (a template's `{param}` placeholder, the whole value: its param's, filled
  # later -- a chain read before the params are filled keeps it)
  if (is.character(v) && length(v) == 1L && grepl("^\\{[A-Za-z_.][A-Za-z0-9_.]*\\}$", v)) return(v)
  if (ty$kind == "logical") {
    if (is.character(v) && length(v) == 1L) {
      if (v %in% c("yes", "no")) return(identical(v, "yes"))
      stop(.spec_read_file(), ": ", a, " takes true or false, not \"", v, "\"", call. = FALSE)
    }
  } else if (ty$kind %in% c("list", "vec", "map") && is.list(v) && !is.object(v)) {
    el <- if (ty$kind == "list") ty$args[[1L]] else ty$args[[2L]]
    for (i in seq_along(v)) if (!is.null(v[[i]])) v[[i]] <- .logical_check(v[[i]], el, a)
  }
  v
}

# every `{fn:, args:}` map inside a value as a tfl_call (recursively)
.calls_in <- function(x) {
  if (!is.list(x) || inherits(x, c("tfl_call", "tfl_item"))) return(x)
  if (!is.null(names(x)) && "fn" %in% names(x) && all(names(x) %in% c("fn", "args", "package"))) {
    return(tfl_call(x$fn, .calls_in(x$args %||% list()), x$package))
  }
  x[] <- lapply(x, .calls_in)
  x
}

# -- writing ----------------------------------------------------------------

#' @rdname tfl_read_output
#' @export
tfl_write_output <- function(x, path) {
  if (!inherits(x, "tfl_output")) stop("tfl_write_output(): `x` is a tfl_output.", call. = FALSE)
  # (a neutral condition of a slot of only R untagged: R/neutral.R)
  if (is.list(x$content) && !inherits(x$content, "tfl_r")) x$content <- .neutral_out_items(x$content)
  # (the file's form first, spec SR0011)
  y <- c(list(spec_version = .spec_version), .output_to_list(x))
  y <- .write_keep_forms(y, path)
  txt <- yaml::as.yaml(y, indent.mapping.sequence = TRUE, handlers = .yaml_out_handlers())
  txt <- .tpl_name_flow(txt)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  .write_utf8_lf(txt, path)
  invisible(path)
}

# A file written over keeps the form of its conditions (SR1535): a condition
# that was a map and says the same R now is that map again, an old `!r`
# stays, a changed one is what the report says.  Every writer of a report's
# file (the widths, the sheets, the template's items, the app) goes through
# tfl_write_output(), so each keeps the forms.  `y`: the report as it is
# written, `path`: the file it goes over (none, or one that does not read:
# `y` as it is).
.write_keep_forms <- function(y, path) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) return(y)
  old <- tryCatch(.yaml_read_file(path, handlers = .yaml_handlers()), error = function(e) NULL)
  if (!is.list(old)) return(y)
  tryCatch(.where_keep_forms(y, old), error = function(e) y)
}

# A report's several templates written as a report file writes them, on
# one line: `template:` `name: [<series>/page_standard,
# <series>/style_table]` (yaml writes the list a line a name)
.tpl_name_flow <- function(txt) {
  x <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
  at <- which(x == "template:")
  if (!length(at)) return(txt)
  i <- at[[1L]] + 1L
  while (i <= length(x) && startsWith(x[i], "  ")) {
    if (x[i] == "  name:") {
      j <- i + 1L
      while (j <= length(x) && grepl("^    - [^ {\\[]", x[j])) j <- j + 1L
      if (j > i + 1L) {
        nm <- sub("^    - ", "", x[(i + 1L):(j - 1L)])
        x <- c(x[seq_len(i - 1L)], paste0("  name: [", paste(nm, collapse = ", "), "]"),
               x[-seq_len(j - 1L)])
      }
      break
    }
    i <- i + 1L
  }
  paste0(paste(x, collapse = "\n"), if (endsWith(txt, "\n")) "\n" else "")
}

# written: !r and !unset by their tags; a logical as true / false (not
# yes / no, which the reader keeps as text)
.yaml_out_handlers <- function() {
  list(tfl_r = function(x) structure(as.character(x), tag = "!r"),
       tfl_unset = .unset_out,
       logical = .yaml_logical)
}

# the plain list a tfl_output is written as (NA scalars left out; a
# tfl_call as {fn, args}; an item as `- fn: {args}`)
.output_to_list <- function(x) {
  y <- list(id = x$id, kind = x$kind)
  if (!is.na(x$label)) y$label <- x$label
  # a table's or listing's definitions are its `data:` list (a listing's map
  # then says only that it prints the last of them); the ARD keeps the analyses
  defs <- if (x$kind %in% .kind_tabular()) x$ard$analysis_data
  rw_out <- identical(x$kind, "table") && !inherits(x$content, "tfl_r") && .data_map_is_rework(x$data)
  ard <- x$ard
  if (length(defs)) {
    ard$analysis_data <- NULL
    y$data <- lapply(.calls_out(defs), function(r) .data_row_out(.seqs_out(r, .seq_keys$analysis_data)))
    # a map that says more than that (a listing's map that names a row
    # other than the last) has no place beside the list: `analysis: data:`
    # (a listing's records are its rows, spec 9-3: no where / sort on it)
    if (!is.null(x$data) && !.data_map_trivial(x) && !rw_out) ard$data <- x$data
  }
  if (length(ard)) y[["analysis"]] <- .ard_seqs_out(.calls_out(ard))
  # (only analyses: the list, spec SR0120; with other parts, the map, DP-2)
  if (.is_map(y[["analysis"]]) && identical(names(y[["analysis"]]), "analyses")) {
    y[["analysis"]] <- y[["analysis"]][["analyses"]]
  }
  if (!is.null(x$data) && !length(defs) && !rw_out &&
      !(identical(x$kind, "table") && .data_map_bare_ard(x$data))) {
    y$data <- .calls_out(x$data)
    # (a figure's data rows)
    if (is.list(y$data) && is.null(names(y$data))) y$data <- lapply(y$data, .data_row_out)
  }
  if (length(x$codelists)) y$codelists <- x$codelists
  y$content <- if (inherits(x$content, "tfl_r")) x$content else .items_to_list(x$content)
  # (DP-2: place pending, see S1)  a table's rework steps: the first item
  if (rw_out) y$content <- c(list(list(rework = .calls_out(x$data))), y$content)
  if (length(x$tokens)) y$tokens <- .calls_out(x$tokens)
  if (length(x$page)) y$page <- .calls_out(x$page)
  # a kind's own parts beside the common ones (a figure's template, plot,
  # plots, compose): the report keys only (.output_keys, as the reader reads)
  extra <- setdiff(names(x)[!vapply(x, is.null, NA)], .output_fields)
  .output_keys_check(extra, x$kind, paste0("tfl_write_output(): ", x$id))
  for (k in extra) y[[k]] <- .calls_out(x[[k]])
  # a template's arguments: a named vector as a map (`labels: {AGE: ...}`),
  # written directly under `template:`, beside `name:` -- the one form a
  # file has, whatever the template turns out to be (a figure design's
  # preset too: #1085)
  if (is.list(y$template) && !is.null(y$template$name)) {
    t <- .named_as_map(y$template)
    y$template <- c(list(name = .tpl_name_out(t$name)), t[["args"]], t[setdiff(names(t), c("name", "args"))])
  }
  # (in the list's order, canon 11-28 CANON-3: who it is, the layers it
  # picks, the named things several steps use -- codelists before data --,
  # the steps, the rest, the run control last)
  y[order(match(names(y), .output_keys$key))]
}

# a value's named vectors as maps, through lists
.named_as_map <- function(x) {
  if (inherits(x, c("tfl_r", "tfl_unset"))) return(x)
  if (is.atomic(x) && length(names(x))) return(as.list(x))
  if (is.list(x)) x[] <- lapply(x, .named_as_map)
  x
}

# (the parts tfl_output() itself holds: R/spec_old_forms.R): the keys of a
# report file that are its fields, and the fields -- the same but the
# analysis step, which the file writes `analysis:` and the object holds as
# its field `ard` (canon 11-15)
.output_yaml_keys <- .output_keys$key[.output_keys$field]
.output_fields <- replace(.output_yaml_keys, .output_yaml_keys == "analysis", "ard")

# A report with definitions writes them as its `data:` list: a map beside
# them has no place.  A table's bare {source: ard} says nothing; a listing's
# {source: dataset, data: <id>} says it prints that definition (the last)
.data_map_trivial <- function(x) {
  d <- x$data
  if (is.null(d) || !length(d)) return(TRUE)
  if (identical(x$kind, "table") && .data_map_bare_ard(d)) return(TRUE)
  defs <- x$ard$analysis_data
  last <- as.character(defs[[length(defs)]]$id %||% "")
  identical(x$kind, "listing") && identical(as.character(d$source %||% ""), "dataset") &&
    all(names(d) %in% c("source", "data")) && identical(as.character(d$data %||% ""), last)
}

.calls_out <- function(x) {
  # an R object (a formula, a call) that found its way in: written as !r
  if (is.language(x) || inherits(x, "formula")) return(tfl_r(paste(deparse(x), collapse = "
")))
  if (inherits(x, "tfl_call")) {
    out <- list(fn = x$fn)
    if (!is.null(x$package)) out$package <- x$package
    out$args <- .calls_out(x$args)
    if (x$fn %in% c("listing_col", "rtfreporter::listing_col")) out$args <- .seqs_out(out$args, .seq_keys$listing_col)
    return(out)
  }
  if (inherits(x, c("tfl_r", "tfl_unset"))) return(x)
  # a data frame (a rows<...> value) is its rows, each a map of its cells
  # (NA ones left out), as the reader reads it; the YAML writer would write
  # its columns
  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), function(i) {
      r <- lapply(as.list(x[i, , drop = FALSE]), function(v) {
        if (is.list(v)) v[[1L]] else if (is.factor(v)) as.character(v) else v
      })
      .calls_out(r[!vapply(r, function(v) length(v) == 1L && is.atomic(v) && is.na(v), NA)])
    }))
  }
  # a named vector is a map (`rows = c(AGE = "AGE")`: {AGE: AGE}); the YAML
  # writer would drop its names
  if (is.atomic(x) && !is.object(x) && length(names(x))) return(as.list(x))
  if (!is.list(x)) return(x)
  x[] <- lapply(x, .calls_out)
  x
}

# The keys whose value is a list of names (what the sheets bridge writes as
# a sequence): written as a sequence even when it holds one name, as the
# reader read it (`by: [TRT01A]` read is "TRT01A", written `- TRT01A`)
.seq_keys <- list(
  analysis_data = c("subjects_by", "add", "arrange", "keep", "distinct"),
  analyses = c("by", "strata", "variables", "statistics", "formats"),
  listing_col = "vars")

.seqs_out <- function(x, keys) {
  if (!is.list(x)) return(x)
  for (k in intersect(keys, names(x))) {
    v <- x[[k]]
    if (is.atomic(v) && is.null(names(v)) && length(v) == 1L && !inherits(v, c("tfl_r", "tfl_unset"))) {
      x[[k]] <- as.list(v)
    }
  }
  x
}

.ard_seqs_out <- function(ard) {
  if (!is.list(ard)) return(ard)
  for (part in c("analysis_data", "analyses")) {
    if (is.list(ard[[part]]) && is.null(names(ard[[part]]))) {
      ard[[part]] <- lapply(ard[[part]], .seqs_out, .seq_keys[[part]])
    }
  }
  # an item's condition rows (a data frame, as tfl_template_resolve() gives
  # them) a list of maps, `where` an R condition; its calls' keys sequences
  if (is.list(ard$analyses) && is.null(names(ard$analyses))) {
    ard$analyses <- lapply(ard$analyses, function(a) {
      if (!is.list(a)) return(a)
      if (is.data.frame(a$conditions)) a$conditions <- .cond_df_out(a$conditions)
      if (is.list(a$ards)) a$ards <- lapply(a$ards, .seqs_out, .seq_keys$analyses)
      a
    })
  }
  ard
}

# condition rows as YAML's list of maps: a missing cell no key, a cell of
# several values a sequence, `where` an R condition (!r)
.cond_df_out <- function(cd) {
  lapply(seq_len(nrow(cd)), function(k) {
    m <- list()
    for (p in names(cd)) {
      v <- cd[[p]][[k]]
      if (inherits(v, "tfl_r")) { m[[p]] <- v; next }
      v <- unlist(v)
      if (!length(v) || (length(v) == 1L && (is.na(v) || !nzchar(trimws(v))))) next
      m[[p]] <- if (p == "where") tfl_r(as.character(v)) else if (length(v) > 1L) as.list(v) else v
    }
    m
  })
}

# content items as they are written: `- fn: {args}`
.items_to_list <- function(items) {
  lapply(items, function(it) {
    if (inherits(it, "tfl_plot")) {
      calls <- .items_to_list(it$items)
      # the map form is written back as the map: name, from, calls
      if (identical(it[["form"]], "map")) {
        return(c(list(name = it$fn), if (!is.null(it[["input"]])) list(from = it[["input"]]),
                 list(calls = calls)))
      }
      return(stats::setNames(list(calls), it$fn))
    }
    if (identical(it$fn, ".r")) return(it$args$code)
    if (.is_part(it)) {
      # (a part's card keeps its `id:` and `when:` as any card does: a
      # report's plan_append with the template's id replaces that part)
      out <- stats::setNames(list(.part_out(it$args)), it$fn)
      if (!is.null(it[["when"]])) out$when <- it[["when"]]
      if (!is.null(it[["id"]])) out <- c(list(id = it[["id"]]), out)
      return(out)
    }
    # (a card the report takes away: `- fn: !unset` with its `id:`)
    if (isTRUE(it[["unset"]])) {
      out <- stats::setNames(list(tfl_unset()), it$fn)
      return(if (!is.null(it[["id"]])) c(list(id = it[["id"]]), out) else out)
    }
    a <- .calls_out(it$args)
    # no arguments: an empty map ({}), not an empty sequence
    if (!length(a)) a <- stats::setNames(list(), character())
    out <- stats::setNames(list(a), it$fn)
    # a template report's card: `when:` and `id:` beside the function
    if (!is.null(it[["when"]])) out$when <- it[["when"]]
    if (!is.null(it[["id"]])) out <- c(list(id = it[["id"]]), out)
    out
  })
}

# the data stage's steps as a list: an `!r` step (or a sequence of them,
# which the YAML reader folds into a character vector) as tfl_r, a
# figure's step maps as they are
.data_steps_in <- function(data) {
  # (`data: !unset`, a part's data the layers below give: as it is)
  if (!is.list(data) || is.null(data$steps)) return(data)
  st <- data$steps
  if (inherits(st, "tfl_r")) st <- list(st)
  else if (is.character(st)) st <- lapply(st, tfl_r)
  else if (is.list(st)) st <- lapply(st, function(s) if (is.character(s) && !inherits(s, "tfl_r") && length(s) == 1L) tfl_r(s) else s)
  data$steps <- st
  data
}

# A logical as YAML: true / false, and NA as `.na` -- what the reader reads
# as NA again (`NA` would come back as the text "NA": a table_plan()'s
# `label = NA`, a label built to tell rows apart and dropped, is NA)
.yaml_logical <- function(x) {
  v <- ifelse(is.na(x), ".na", ifelse(x, "true", "false"))
  class(v) <- "verbatim"
  v
}

# A report's code lists as {value, label} entries: a value written alone
# (`TRT01P: [Placebo, Drug A]`) is its own label; a reference to the study's
# list (`SEX: {list: SEX}`, `{list: SEX, codes: [F, M]}`) is kept as one
# (R/codelist_ref.R), made into its rows where the study is known.  A map
# that is not a reference (`SEX: {F: Female, M: Male}`) stops, naming the
# right forms: read as a list, its codes would be its labels.  `study`: the
# study's lists (spec/defaults.yml), which take no reference.
.codelists_norm <- function(cl, id = NULL, study = FALSE) {
  if (!length(cl)) return(list())
  nm <- names(cl) %||% rep("", length(cl))
  out <- lapply(seq_along(cl), function(i) {
    l <- cl[[i]]
    if (.cl_is_ref(l)) return(.cl_ref_norm(l, nm[[i]], id))
    if (is.list(l) && any(nzchar(names(l) %||% ""))) .cl_map_stop(l, nm[[i]], id, study)
    if (!is.list(l)) l <- as.list(l)
    lapply(l, function(e) {
      if (is.list(e)) e else list(value = e, label = e)
    })
  })
  names(out) <- names(cl)
  out
}

# The stop for a code list written as a map of codes to labels
.cl_map_stop <- function(l, v, id, study) {
  k <- names(l)[nzchar(names(l))][1L]
  lab <- l[[k]]
  lab <- if (is.atomic(lab) && length(lab) == 1L && !is.na(lab)) as.character(lab) else "<label>"
  rows <- sprintf("[{value: %s, label: %s}, ...]", k, lab)
  stop(if (study) "spec/defaults.yml `codelists:` " else paste0(if (!is.null(id)) paste0(id, ": "), "codelists: "),
       v, ": a map of codes to labels ({", k, ": ", lab, ", ...}) is not a code list (its codes would ",
       "be lost). Write its rows, ", rows, if (study) paste0(", or its codes alone, [", k, ", ...].") else
         paste0(", or refer to the study's list, {list: ", v, "}."), call. = FALSE)
}
