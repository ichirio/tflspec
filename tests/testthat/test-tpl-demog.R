# demog and stf_t02_demog under the new design (migration batch 1): two templates
# of their own, the variables and `by` required, the analysis set the report's,
# the formats on the ARD side, one value a parameter (the study standard reaches
# them through references only), `!unset` per parameter

b1_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
b1_args <- function(...) utils::modifyList(
  list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("AGEGR1", "SEX")),
  list(...))
b1_fda <- function(...) utils::modifyList(
  list(population = "SAF", by = "TRT01A", continuous = "AGE",
       categorical = c("SEX", "AGEGR1", "RACE", "ETHNIC", "COUNTRY")), list(...))
b1_out <- function(name, args, ..., id = "T-9") {
  # (no `extends`: the template's, stf_t02_demog's content step fixed to none)
  tfl_set_report_set(tfl_output(id, "table",
             template = c(list(name = name), args), ...), "SAF")
}

# A study folder on the sample ADSL (factors as text), with a few values missing:
# RACE of three subjects, SEX of two
b1_defaults <- c("content:", "  - normalize_ard: {}", "  - plan_cells: {categorical: \"{n} ({p})\"}",
                 "  - plan_stub: {name: row_label, before: true}",
                 "  - plan_blanks: {where: between_groups}")
b1_folder <- function(env = parent.frame(), na = TRUE, defaults = b1_defaults) {
  testthat::skip_if_not_installed("haven")
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  sl <- tflspec:::.ai_chr(tflspec::adsl)
  if (na) {
    sl$RACE[which(sl$SAFFL == "Y")[1:3]] <- ""
    sl$SEX[which(sl$SAFFL == "Y")[4:5]] <- NA
  }
  haven::write_xpt(sl, file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "B1-01"))
  # (the study's default configuration, `standard`, which tflplanner::tfl_ai_study_init() names, empty;
  # `defaults`, the content step's default cards, under `content: defaults:`)
  copy_series_templates(d, series = "tflspec_v1")
  set_series_cards(d, defaults[-1L])
  set_series_page(d, list())
  d
}

test_that("population is a shown data-step parameter, the template's set (A2-T Q2)", {
  for (n in c("demog", "stf_t02_demog", "summary", "disposition")) {
    p <- tflspec:::.tpl_get(n, "test")$params$population
    expect_false(isTRUE(p$hidden), info = n)
    expect_identical(p$step, "data", info = n)
    expect_identical(p$choices, "populations", info = n)
    expect_identical(tflspec:::.tpl_set_param(n), "population", info = n)
  }
  # (the template holds the set's default, canon 11-15 (1): DM's SAF;
  # disposition's set has no one id: required)
  for (n in c("demog", "stf_t02_demog", "summary")) {
    p <- tflspec:::.tpl_get(n, "test")$params$population
    expect_identical(p$default, "SAF", info = n)
    expect_identical(p$tier, "key", info = n)
    expect_false(p$required, info = n)
  }
  p <- tflspec:::.tpl_get("disposition", "test")$params$population
  expect_null(p$default)
  expect_true(p$required)
  s <- b1_study()
  # (the set written by tfl_set_report_set(): the argument filled, not a study default)
  o <- tfl_set_report_set(tfl_output("T-9", "table",
                  template = c(list(name = "demog"), b1_args()[-1L])), "SAF")
  r <- tfl_resolve_output(o, s)
  expect_identical(r$ard$analysis_data[[1L]]$population, "SAF")
  expect_false("population" %in% attr(r, "template")$study)
  # written as the argument: the same report
  o2 <- tfl_output("T-9", "table", template = c(list(name = "demog"), b1_args()))
  r2 <- tfl_resolve_output(o2, s)
  expect_identical(r2$ard, r$ard)
  expect_identical(r2$content, r$content)
  # no set anywhere: the template's own, SAF
  o4 <- tfl_output("T-9", "table", template = c(list(name = "demog"), b1_args()[-1L]))
  expect_identical(tfl_resolve_output(o4, s)$ard$analysis_data[[1L]]$population, "SAF")
  # the argument and another set beside it (the report's data map): written twice
  o3 <- tfl_output("T-9", "table", template = c(list(name = "demog"), b1_args()))
  o3$data <- list(source = "code", population = "ITT")
  expect_error(tfl_resolve_output(o3, s), "the set is written twice")
})

test_that("a default demog report prints the arm names, then Characteristic and (N=n) under them", {
  d <- b1_folder(defaults = "content:")
  tfl_write_output(b1_out("demog", b1_args()[-1L]), file.path(d, "spec", "outputs", "T-9.yml"))
  f <- suppressMessages(tfl_run_output("T-9", dir = d))
  rtf <- paste(readLines(f, warn = FALSE), collapse = "
")
  expect_match(rtf, "(N=", fixed = TRUE)
  expect_match(rtf, "Characteristic", fixed = TRUE)
})

test_that("the study standard reaches demog through its references; other verbs lay under it", {
  s <- b1_study()
  o <- b1_out("demog", b1_args()[-1L])
  r <- tfl_resolve_output(o, s)
  tp <- attr(r, "template")
  # the fixture's defaults.yml: the stub, the blank rows, the rule, the cell
  # (the old study header is the layouts' own default on spec-v3, canon CG-5)
  # (the analysis set is no study reference: the report's, A2-T)
  expect_setequal(tp$study, c("count_cell", "stub_name", "stub_before", "blanks",
                              "blanks_first", "blanks_last", "blanks_counted", "border_header"))
  expect_identical(tp$args$blanks, "between_groups")
  expect_identical(vapply(tp$args$count_cell, as.character, ""), c("n == 0 ~ '0'", "{n:.0f} ({p:.1f%})"))
  expect_identical(tp$args$stub_name, "row_label")
  fns <- vapply(r$content, `[[`, "", "fn")
  expect_true(all(c("plan_col_header", "plan_blanks", "plan_stub", "plan_style") %in% fns))
  # ... and the template's items are the ones that carry them: nothing from the layers
  from <- vapply(r$content, function(it) it$from %||% "own", "")
  expect_true(all(from[fns %in% c("plan_col_header", "plan_blanks", "plan_stub", "plan_style", "plan_cells")] ==
                    "template:demog"))
  # a study with none of them: today's output, nothing made
  # (its copy of the series with a style_table of no cards, canon 12-01 :515)
  d2 <- withr::local_tempdir()
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d2, recursive = TRUE)
  writeLines(c("name: style_table", "label: Standard table look"),
             file.path(tflspec:::.study_series_root(d2), "tflspec_v1", "templates", "style_table.yml"))
  s2 <- tfl_read_study_spec(d2)
  r2 <- tfl_resolve_output(o, s2)
  # (the old study header is the layouts' own default on spec-v3, canon CG-5)
  expect_setequal(vapply(r2$content, `[[`, "", "fn"),
                  c("normalize_ard", "table_plan", "plan_cells", "plan_labels", "plan_col_header",
                    "plan_stub", "plan_paginate_rows"))
  expect_length(attr(r2, "template")$study, 0L)
  # the report's value wins over the study's reference
  o3 <- b1_out("demog", c(b1_args()[-1L], list(blanks = FALSE)))
  b <- Filter(function(it) it$fn == "plan_blanks", tfl_resolve_output(o3, s)$content)[[1L]]$args
  expect_identical(b$where, NULL)
  expect_false(b$first)
  # max_rows is a reference (canon 1.29); a defaults.yml item of a verb the template does
  # not emit is laid under it (demog's set is [defaults], canon 1.27 and 1.32)
  # (the study's cards in its copy of the series, canon 12-01 :515)
  d3 <- withr::local_tempdir()
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d3, recursive = TRUE)
  set_series_cards(d3, c("  - plan_paginate_rows: {max_rows: 40}", "  - plan_cell_style: {bold: true}"))
  s3 <- tfl_read_study_spec(d3)
  r3 <- tfl_resolve_output(o, s3)
  expect_identical(Filter(function(it) it$fn == "plan_paginate_rows", r3$content)[[1L]]$args,
                   list(max_rows = 40L, split = "group_safe"))
  expect_true("plan_cell_style" %in% vapply(r3$content, `[[`, "", "fn"))
  # the page of the study stays
  expect_true(length(r3$page$header) > 0L)
  # the program writes the resolved values
  code <- paste(tfl_content_code(r), collapse = "\n")
  expect_match(code, "blanks = \"between_groups\"", fixed = TRUE)
  expect_match(code, "border_header = rtf_border(top = TRUE, bottom = TRUE)", fixed = TRUE)
  expect_match(code, "study defaults:", fixed = TRUE)
})

test_that("style: stf_t02_demog is fixed; its set's name is always its set", {
  s <- b1_study()
  size <- function(o, study = s) {
    ro <- tfl_resolve_output(o, study)
    ps <- Filter(function(it) it$fn == "plan_style", ro$content)
    if (length(ps)) ps[[length(ps)]]$args$font_size_half_points
  }
  a <- b1_args()[-1L]
  # stf_t02_demog's own set "stf_t02": demog may name it, stf_t02_demog fixes it
  expect_identical(size(b1_out("demog", c(a, list(style = "stf_t02")))), 16L)
  expect_identical(size(b1_out("stf_t02_demog", b1_fda()[-1L])), 16L)
  expect_identical(tflspec:::.tpl_registry$stf_t02_demog$params$style$default, "stf_t02")
  expect_null(tflspec:::.tpl_registry$stf_t02_demog$params$style$study)
  # a name the series has not got stops, naming it
  expect_error(size(b1_out("demog", c(a, list(style = "nope")))), "nope")
})

# ---- !unset, one test per template looping every parameter --------------------

# What each parameter stands for: `args` (over the base) that make the step happen, and
# `pat`, what the step's code has (the inner calls' code and the ARD's).  Under `!unset` the
# program has nothing of it: no call, no argument, no `if`.
b1_unset_probe <- list(
  subset = list(args = list(subset = "AGE > 0"), pat = "AGE > 0"),
  data_id = list(args = list(data = "ADSL2", data_id = "my_set"), pat = "my_set"),
  formats = list(args = list(), pat = "formats"),
  total = list(args = list(total = TRUE), pat = "plan_total|overall"),
  missing_row = list(args = list(missing_row = TRUE), pat = "Missing|is\\.factor|if \\("),
  order = list(args = list(order = c("SEX", "AGE")), pat = "plan_levels\\(variable",
               stf = list(args = list(order = c("COUNTRY", "SEX", "AGE")), pat = "COUNTRY\",\\s*\"SEX")),
  labels = list(args = list(), pat = "plan_labels"),
  categorical_levels = list(args = list(categorical_levels = list(SEX = c("M", "F"))), pat = "M, F|\"M\", \"F\""),
  cells = list(args = list(), pat = "Mean \\(SD\\)"),
  sd_missing = list(args = list(), pat = "\\(-\\)",
                    stf = list(args = list(cells = tflspec:::.tpl_demog_cells))),
  count_cell = list(args = list(count_cell = "{n} ({p})"), pat = "\\{n\\} \\(\\{p\\}\\)"),
  total_label = list(args = list(total = TRUE, total_label = "All"), pat = '"All"'),
  header_n = list(args = list(col_header = "{col}\nN={n}"), pat = "N=\\{n\\}"),
  col_header = list(args = list(col_header = "{col}\nN={n}"), pat = "plan_col_header"),
  # (`demog_off`: demog's own header, which has a stub and Characteristic, is off for the probe;
  # stf_t02_demog fixes its header)
  heading = list(args = list(heading = "Characteristic"), pat = "Characteristic", demog_off = TRUE),
  stub_name = list(args = list(stub_name = "rl"), pat = 'name = "rl"', demog_off = TRUE,
                   stf = list(args = list(heading = tfl_unset()))),
  stub_before = list(args = list(stub_before = TRUE), pat = "before = TRUE", demog_off = TRUE,
                     stf = list(args = list(heading = tfl_unset()))),
  widths = list(args = list(widths = "auto"), pat = "plan_columns"),
  max_rows = list(args = list(max_rows = 12), pat = "max_rows"),
  blanks = list(args = list(blanks = TRUE), pat = "where"),
  blanks_first = list(args = list(blanks = TRUE, blanks_first = TRUE), pat = "first = TRUE"),
  blanks_last = list(args = list(blanks = TRUE, blanks_last = TRUE), pat = "last = TRUE"),
  blanks_counted = list(args = list(blanks = TRUE, blanks_counted = TRUE), pat = "counted"),
  border_header = list(args = list(border_header = list(top = TRUE)), pat = "border_header"),
  border_group = list(args = list(border_group = list(bottom = TRUE)), pat = "border_group"))

# the code of a template's expansion: its items' and its ARD's
b1_code <- function(x) {
  paste(c(vapply(x$content, function(it) paste(tfl_item_code(it), collapse = "
"), ""),
          deparse(x$ard)), collapse = "
")
}

b1_unset_loop <- function(name, base) {
  t <- tflspec:::.tpl_registry[[name]]
  s <- b1_study()
  for (p in names(t$params)) {
    flag <- t$params[[p]]$unset
    info <- paste(name, p, flag)
    if (isTRUE(t$params[[p]]$fixed_value)) {
      # a value the template fixes (canon 1.30) is no parameter: giving it, `!unset` too, stops
      args <- base
      args[[p]] <- tfl_unset()
      expect_error(tfl_template_expand(name, args), sprintf("there is no `%s` parameter", p), info = info)
      next
    }
    expect_true(flag %in% c("omit", "step_off", "stop"), info = info)
    args <- base
    args[[p]] <- tfl_unset()
    if (identical(flag, "stop")) {
      # the body needs a value: stop, naming the parameter
      expect_error(tfl_template_expand(name, args), sprintf("'%s', so `!unset` cannot be used", p), info = info)
      next
    }
    if (identical(p, "style")) {
      # the style set is a layer of the report: none when unset (the FDA look's font is the set's)
      o <- tfl_set_report_set(tfl_output("T-9", "table", template = c(list(name = name), args[-1L])), "SAF")
      r <- tfl_resolve_output(o, s)
      expect_false(any(vapply(r$content, function(it) identical(it$args$font, "Arial"), NA)), info = info)
      expect_identical(r$page$rtf_page$orientation, "landscape", info = info)  # (the series page's)
      next
    }
    # the parameter left out: the template runs, records it, and its step/argument is gone
    expect_no_error(y <- tfl_template_expand(name, args))
    expect_true(p %in% y$unset, info = info)
    expect_false(p %in% y$given, info = info)
    pr <- b1_unset_probe[[p]]
    expect_false(is.null(pr), info = paste("no probe for", info))
    # (the FDA look has the step by default: its probe turns the other cause of it off)
    if (identical(name, "stf_t02_demog") && !is.null(pr$stf)) pr$args <- utils::modifyList(pr$args, pr$stf$args)
    if (identical(name, "stf_t02_demog") && !is.null(pr$stf$pat)) pr$pat <- pr$stf$pat
    if (identical(name, "demog") && isTRUE(pr$demog_off)) pr$args["col_header"] <- list(NULL)
    on <- utils::modifyList(base, pr$args, keep.null = TRUE)
    cl <- list(TRT01A = c("Drug X", "Control"))
    x <- tfl_template_expand(name, on, codelists = cl)
    un <- on
    un[[p]] <- tfl_unset()
    z <- tfl_template_expand(name, un, codelists = cl)
    # with a value (or the default) the step's code is there ...
    expect_match(b1_code(x), pr$pat, info = paste(info, "on"))
    # ... and under `!unset` nothing of it is: no call, no argument, no `if`
    expect_no_match(b1_code(z), pr$pat, info = paste(info, "off"))
  }
}

test_that("demog: every parameter under `!unset` behaves as its flag says", {
  b1_unset_loop("demog", b1_args(categorical = c("SEX", "RACE")))
  # the flags are one place per parameter
  fl <- vapply(tflspec:::.tpl_registry$demog$params, `[[`, "", "unset")
  expect_setequal(names(fl)[fl == "stop"], c("population", "continuous", "categorical", "by", "data", "missing_label"))
  expect_setequal(names(fl)[fl == "step_off"],
                  c("subset", "total", "missing_row", "labels", "sd_missing", "header_n", "col_header", "style"))
  expect_identical(fl, vapply(tflspec:::.tpl_registry$stf_t02_demog$params, `[[`, "", "unset"))
})

test_that("stf_t02_demog: every parameter under `!unset` behaves as its flag says", {
  b1_unset_loop("stf_t02_demog", b1_fda())
})

# ---- appended cards -------------------------------------------------------------

test_that("an appended plan_paginate_rows(max_rows) keeps split; an appended plan_labels changes one label", {
  s <- b1_study()
  for (n in c("demog", "stf_t02_demog")) {
    a <- (if (n == "demog") b1_args() else b1_fda())[-1L]
    o <- b1_out(n, a, content = list(
      tfl_item("plan_paginate_rows", list(max_rows = 12L)),
      tfl_item("plan_labels", list(variable = list(SEX = "Gender")))))
    r <- tfl_resolve_output(o, s)
    pr <- Filter(function(it) it$fn == "plan_paginate_rows", r$content)
    expect_length(pr, 1L)
    expect_identical(pr[[1L]]$args, list(max_rows = 12L, split = "group_safe"))
    pl <- Filter(function(it) it$fn == "plan_labels", r$content)
    expect_length(pl, 1L)
    lab <- pl[[1L]]$args$variable
    expect_identical(lab$SEX, "Gender")
    # the other labels are the template's
    base <- Filter(function(it) it$fn == "plan_labels",
                   tfl_resolve_output(b1_out(n, a), s)$content)[[1L]]$args$variable
    expect_identical(lab[setdiff(names(lab), "SEX")], base[setdiff(names(base), "SEX")])
  }
})
