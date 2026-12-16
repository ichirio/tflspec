# The company layer of the template SPEC (_archive/template-preset-spec-
# design-2026-10-17.md, sections 8 and 8.1): a company's templates are an R
# package of its own.  It registers them when it is loaded (tfl_template(),
# usually a thin wrapper of a tflspec template with the company's
# defaults), exports the function its reports' programs call (the A use,
# which calls tfl_template_run()), and tests them (tfl_test_templates()).

#' Register a template
#'
#' A template's definition: its kind, the layout it is built on, its few
#' parameters ([tfl_param()]) and its body, a function of the parameters'
#' values and the report's context that returns the report's items.  A
#' company's package calls it when it is loaded (`.onLoad()`); a study has
#' no templates of its own (a report of a study changes a template's
#' arguments or adds cards after it).  The usual body is a tflspec
#' template's with the company's defaults ([tfl_template_params()] to
#' start from, [tfl_template_expand()] in the body).
#'
#' A name already registered is replaced, with a message (a company's
#' `demog` over tflspec's: the package loaded later wins).  The look -- the
#' rows a page, column widths, the digits, the blank rows, the style -- may
#' be a parameter with a default, like any other not decided by the
#' template's purpose and scope.
#'
#' @param name The template's name (`"acme_demog"`).
#' @param kind `"table"`, `"figure"` or `"listing"`.
#' @param layout The layout it is built on (`"summary"`, `"hierarchical"`,
#'   ...), or its own name for a layout of its own.
#' @param params Its parameters, a list of [tfl_param()].
#' @param body `function(a, ctx)`: `a` the parameters' values by name (the
#'   report's, else their defaults), `ctx` the report's `codelists` and the
#'   study's `population` (its analysis sets); returns `list(ard = , data =
#'   , content = )`, `content` a list of [tfl_item()].  A figure's body
#'   returns its design (`data` its steps, `content` its layers, `plot` its
#'   settings) and `call_steps`: how many of the data's last steps (the
#'   statistics, the fit) its call makes from the data the steps before
#'   them make.
#' @param label What it makes, in a few words; `NULL` none.
#' @param call The function a report's program calls for it (the A use);
#'   `NULL`: [tfl_tpl()] for a table or a listing (`tfl_tpl(ard,
#'   "<name>", ...)`), `tpl_<name>` for a figure.
#' @param example Its parameters for a try (a named list): what
#'   [tfl_test_templates()] runs it with, beside the defaults; `NULL` none.
#' @param ai `TRUE` to list it in the AI requests that answer with
#'   templates (`tflplanner::tfl_ai_prepare(templates = TRUE)`).
#' @param extends The `extends` its reports take when they write none:
#'   files for every step, `"none"`, or a list by step (`list(content =
#'   "none")`); `NULL`: a template not yet migrated.
#' @param extends_fixed The steps whose `extends` the template fixes:
#'   another value stops.
#' @return `name`, invisibly.
#' @examples
#' tfl_template("my_ages", kind = "table", layout = "summary",
#'   params = list(tfl_param("population", "SAF", doc = "the analysis set's id")),
#'   body = function(a, ctx) tfl_template_expand("summary",
#'     list(population = a$population, by = "TRT01A", continuous = "AGE"),
#'     codelists = ctx$codelists, population = ctx$population))
#' tfl_templates()[, c("name", "package")]
#' @export
tfl_template <- function(name, kind = "table", layout, params,
                         body, label = NULL, call = NULL, example = NULL, ai = FALSE,
                         extends = NULL, extends_fixed = character()) {
  fn <- "tfl_template()"
  if (!is.character(name) || length(name) != 1L || !grepl("^[A-Za-z][A-Za-z0-9_.]*$", name)) {
    .ard_stop(sprintf("%s: `name` is one name of letters, digits, '_' and '.'.", fn))
  }
  kind <- match.arg(kind, .kinds())
  if (!is.character(layout) || length(layout) != 1L || !nzchar(layout)) {
    .ard_stop(sprintf("%s: `layout` is the layout's name (\"summary\").", fn))
  }
  if (!is.list(params) || !all(vapply(params, inherits, NA, "tfl_param"))) {
    .ard_stop(sprintf("%s: `params` is a list of tfl_param().", fn))
  }
  if (!is.function(body) || length(formals(body)) < 2L) {
    .ard_stop(sprintf("%s: `body` is function(a, ctx).", fn))
  }
  pkg <- environmentName(topenv(parent.frame()))
  if (identical(pkg, "R_GlobalEnv")) pkg <- "(session)"
  old <- get0(name, envir = .tpl_registry, inherits = FALSE)
  if (!is.null(old)) {
    message(sprintf("%s: %s's template %s replaces %s's.", fn, pkg, name, old$package %||% "tflspec"))
  }
  .tfl_template(name, kind, layout, params, body, label = label, call = call, package = pkg,
                example = example, ai = ai, extends = extends, extends_fixed = extends_fixed)
  invisible(name)
}

# A template's parameters a report gives: those marked hidden left out
.tpl_shown <- function(params) Filter(function(p) !isTRUE(p$hidden), params)

#' A template's parameters
#'
#' The parameters of a registered template, to start a template of one's
#' own from (a company's `demog` with its own default cells).
#'
#' @param name The template's name.
#' @return A named list of [tfl_param()]; change one's `default` and pass
#'   them to [tfl_template()].  Each has `unset`: what `!unset` does to it
#'   (`"omit"`, `"stop"` or `"step_off"`), `NA` for a template not yet migrated.
#' @examples
#' p <- tfl_template_params("demog")
#' names(p)
#' p$cells$default
#' @export
tfl_template_params <- function(name) {
  t <- .tpl_get(name, "tfl_template_params()")
  # `unset` (what `!unset` does to the parameter) is stated for a migrated
  # template only; NA for the others (`!unset` leaves the argument out)
  lapply(t$params, function(p) {
    if (!.tpl_layered(t$name)) p["unset"] <- list(NA_character_)
    p
  })
}

#' Run a template: its table plan
#'
#' The A use of any registered template: its items run on the data, as a
#' report's content.  tflspec's `tpl_<name>()` and a company's exported
#' functions call this.  A study's defaults are not in it; the program adds
#' them after the call.
#'
#' @param name The template's name.
#' @param x The data its items run on: the ARD (a table), the dataset (a
#'   listing).
#' @param ... Its parameters, by name.
#' @param codelists The report's code lists: as [tfl_read_output()] reads
#'   them, or the values in order, `list(TRT01A = c("Drug X", "Control"))`.
#' @param sets The study's analysis sets (`data.yml`'s populations), for
#'   their labels; `NULL` none.
#' @return What the template's items make: a [rtfreporter::table_plan()]
#'   for a table or a listing.
#' @examples
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   saf <- adsl[adsl$SAFFL == "Y", ]
#'   ard <- cards::bind_ard(cards::ard_tabulate(saf, variables = TRT01A),
#'                          cards::ard_summary(saf, by = TRT01A, variables = AGE))
#'   plan <- tfl_template_run("summary", ard, population = "SAF", by = "TRT01A", continuous = "AGE")
#' }
#' @export
tfl_template_run <- function(name, x, ..., codelists = NULL, sets = NULL) {
  .tpl_object(name, x, list(...), codelists = codelists, population = sets)
}

# ---- the look ------------------------------------------------------------------

# The look: the verbs (and of a verb, its arguments) the study's styles and
# defaults say.  An item of them from a template (a parameter's default, or
# the template's own) sits under the study's layers.  NULL: any of the
# verb's arguments.  (The stub's `vars` and `name` are the table's
# keys and the column the header names: its shape.  A listing's column
# widths are its columns' definition, decided 10/18: plan_listing()'s
# `cols` is not the look.)
.tpl_look <- list(
  plan_style = NULL, plan_blanks = NULL, plan_columns = NULL, plan_digits = NULL,
  plan_cell_style = NULL, plan_stub = c("indent", "before", "group_summary"),
  plan_paginate_rows = "max_rows", plan_listing = "type")

# The arguments of a look verb that say the shape: an item with one of them
# is the shape, over the study's layers.  plan_stub(vars =) names the stub's
# columns -- the study's plan_stub(name, before) must not take them away.
.tpl_shape_keys <- list(plan_stub = "vars")

# An item of the look: a look verb with none of its shape keys.  (The blank
# row between a table's parts -- pk_conc's listing and its summary -- is
# the table's shape: the study's plan_blanks() between groups must not take
# it away.)
.tpl_is_look <- function(it) {
  it$fn %in% names(.tpl_look) && !any(names(it$args) %in% .tpl_shape_keys[[it$fn]]) &&
    !identical(it$args$where, "between_parts")
}

# What is wrong with a template's definition: a parameter with no type, the
# analysis set or the treatment with no study source, no `subset` / `where`,
# or a body that stops with its example (the template's example, `example =`
# of tfl_template(), tflspec's own examples, and its parameters' defaults).
# One row a finding; no rows: none.  (The look as a parameter is no finding:
# the look is a parameter with a default, like any other.)
.tpl_findings <- function(t) {
  rows <- list()
  row <- function(p, fn, arg, status) rows[[length(rows) + 1L]] <<- data.frame(
    template = t$name, param = p, fn = fn, arg = arg, status = status, stringsAsFactors = FALSE)
  ctx <- list(codelists = NULL, population = NULL,
              template = list(name = t$name, label = t$label))
  run <- function(a) tryCatch(suppressMessages(suppressWarnings(t$body(a, ctx))),
                              error = function(e) e)
  ex <- t$example %||% .tpl_examples[[t$name]] %||% list()
  base <- tryCatch(.tpl_args(t, ex, "tfl_test_templates()"), error = function(e) e)
  x0 <- if (inherits(base, "error")) base else run(base)
  # a parameter with no type of its own: its input field is a guess
  for (p in t$params) if (isTRUE(p$guessed)) {
    row(p$name, NA_character_, NA_character_, sprintf("no type (guessed: %s)", p$type))
  }
  # the analysis set or the treatment, not read from the study standard
  # (but a treatment the report must write: .tpl_report_writes())
  for (p in t$params) if (.tpl_study_kind(p) && is.null(p$study) && !.tpl_report_writes(p)) {
    row(p$name, NA_character_, NA_character_, "no study source (population / treatment)")
  }
  if (inherits(x0, "error")) {
    row(NA_character_, NA_character_, NA_character_, paste("not checked:", conditionMessage(x0)))
  } else {
    # the standard pair: which subjects (`subset`) for a template of data of
    # its own, which records (`where`) for one of records data
    ds <- .tpl_data_read(x0)
    if (length(ds) && !"subset" %in% names(t$params)) {
      row("subset", NA_character_, NA_character_, "no subset")
    }
    if (any(toupper(ds) != "ADSL") && !"where" %in% names(t$params)) {
      row("where", NA_character_, NA_character_, "no where (a records template)")
    }
  }
  if (!length(rows)) {
    return(data.frame(template = character(), param = character(), fn = character(),
                      arg = character(), status = character(), stringsAsFactors = FALSE))
  }
  unique(do.call(rbind, rows))
}

# The datasets a template's items read: its analysis data's (a listing's
# records row's too), its data's (a records map's dataset, a figure's read step)
.tpl_data_read <- function(x) {
  ad <- x$ard$analysis_data %||% list()
  ids <- vapply(ad, function(e) e$id %||% "", "")
  from <- unlist(lapply(ad, function(e) if (is.null(e$code)) e$from))
  st <- x$data$steps
  reads <- if (is.list(st) && !inherits(st, "tfl_r")) unlist(lapply(st, function(s)
    if (is.list(s) && identical(s$step, "read")) s$dataset))
  unique(c(setdiff(from, ids), x$data$dataset, reads))
}

# A parameter that is the analysis set or the treatment: by its name, or a
# treatment variable as its default
.tpl_study_kind <- function(p) {
  !isTRUE(p$no_study) &&
    (p$name %in% c(names(.tpl_study_by_name), "pop", "arm", "trt", "treatment") ||
       any(as.character(unlist(p$default)) %in% c("TRT01A", "TRT01P", "TRTA", "TRTP", "ARM",
                                                  "ACTARM")))
}

#' Test templates: each has its types, its study sources and its standard pair
#'
#' Runs each template's body with its example and lists what is wrong
#' with its definition: a parameter with no type ([tfl_param()]'s `type`,
#' nor tflspec's for its name): an input form guesses its field from the
#' default; and the analysis set or the treatment not read from the study
#' standard (no `study =`).  A study's value of them is the study's, not
#' each report's.  So is a template of data of its own without `subset`,
#' and one of records data without `where` ([tfl_templates()]: the standard
#' pair).  A parameter that is the look (the rows a page, column widths,
#' the digits, the blank rows, the style) is not listed: the look is a
#' parameter with a default, like any other.
#' tflspec's own templates have no finding; a company's package tests its
#' own with it (one line in its tests).
#'
#' @param names The templates; `NULL`: every one registered.
#' @return A data frame, one row a finding: a parameter with no type (`"no type (guessed: <type>)"`),
#'   one with no study source (`"no study source (population / treatment)"`),
#'   a template without the standard pair (`"no subset"`, `"no where (a
#'   records template)"`)
#'   or a template whose run stopped (`"not checked: ..."`):
#'   `template`, `param`, `fn`, `arg`, `status`.  No rows: none.
#' @examples
#' tfl_test_templates("demog")
#' @export
tfl_test_templates <- function(names = NULL) {
  nm <- names %||% sort(ls(.tpl_registry))
  out <- lapply(nm, function(n) .tpl_findings(.tpl_get(n, "tfl_test_templates()")))
  do.call(rbind, out)
}

# ---- the examples -------------------------------------------------------------

# An example of each tflspec template's parameters: what a company's
# package tests its wrapped templates with
.tpl_examples <- list(
  demog = list(population = "SAF", by = "TRT01A", continuous = "AGE",
               categorical = c("AGEGR1", "SEX", "RACE", "ETHNIC")),
  stf_t02_demog = list(population = "SAF", by = "TRT01A", continuous = "AGE",
                       categorical = c("SEX", "AGEGR1", "RACE", "ETHNIC", "COUNTRY")),
  summary = list(population = "SAF", by = "TRT01A", continuous = "AGE"),
  disposition = list(population = "SAF", by = "TRT01A", categorical = "EOSSTT"),
  hierarchical = list(population = "SAF", hierarchy = c("AEBODSYS", "AEDECOD")),
  ae_pt_freq = list(population = "SAF", min_pct = 5),
  ae_max_grade = list(population = "SAF", grade_levels = c("MILD", "MODERATE", "SEVERE")),
  ae_overview = list(population = "SAF", by = "TRT01A"),
  shift = list(population = "SAF", data_id = "adlb_shift", by_levels = c("Drug X", "Control")),
  lab_shift = list(population = "SAF", visit = "CYCLE 2 DAY 1", params = c("ALT", "AST")),
  listing = list(data = "ADAE", columns = list(list(vars = "USUBJID", label = "Subject"))),
  km_table = list(),
  forest_hr = list(param = "PFS", population = "SAF", group = "TRT01A"),
  mean_se = list(param = "SYSBP", data = "ADVS", group = "TRT01A"),
  mean_ci = list(param = "SYSBP", data = "ADVS", group = "TRT01A"),
  waterfall = list(param = "SUMDIAM", where = "AVISIT == \"WEEK 12\""),
  orr = list(),
  stat_block = list(variable = "RESP", cells = list(N = "{N}", "ORR (%)" = "{n} ({estimate:.1f%})")),
  param_change = list(population = "SAF", by = "TRT01A", data = "ADLB", params = c("ALT", "AST"),
                      where = "ANL01FL == \"Y\"",
                      # (the parameters' text: the report's, outside the ARD, canon 1.42)
                      param_labels = list(ALT = "Alanine Aminotransferase (U/L)",
                                          AST = "Aspartate Aminotransferase (U/L)")),
  ae_eair = list(population = "SAF"),
  ancova = list(population = "SAF", data = "ADVS", param = "SYSBP", visit = "CYCLE 2 DAY 1"),
  lab_abnormal = list(population = "SAF", levels = c("LOW", "HIGH"), where = "ONTRTFL == \"Y\""))
