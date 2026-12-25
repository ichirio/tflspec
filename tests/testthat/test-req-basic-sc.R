# Small tests of rows of chapters 1, 4 and 5 whose earlier test proved less than
# the row says (the weak list of the matrix reading, 12-25).  One test a row,
# its number in the title.  The tables the package is compared with are written
# in by hand from the spec; the tests do not read the spec.  Fictional data only.

# ---- 1-13, 1-14, 1-15: the cards a kind's content may use ----------------------------

wc_kind_cards <- function(kind) {
  t <- tflspec:::.tpl_kinds_table()
  sort(unique(c(t$creators[[kind]], t$cards[[kind]])))
}

test_that("SR0145 a table's content may use the cards of the spec's table, and no others", {
  spec <- c("normalize_ard", "table_plan",
            "plan_sort", "plan_digits", "plan_levels", "plan_labels",
            "plan_nest", "plan_total", "plan_stat_groups", "plan_cells", "plan_filter", "plan_compare",
            "plan_stub", "plan_row_group", "plan_append", "plan_blanks", "plan_hide", "plan_empty",
            "plan_col_header", "plan_columns",
            "plan_paginate_group", "plan_paginate_rows", "plan_paginate_cols",
            "plan_style", "plan_cell_style",
            "plan_titles", "plan_footnotes", "plan_after")
  expect_identical(wc_kind_cards("table"), sort(spec))
  for (fn in spec) expect_true("table" %in% tflspec:::.tpl_card_kinds(fn), info = fn)
})

test_that("SR0148 a listing's content may use the cards of the spec's table, and no others", {
  spec <- c("plan_listing", "plan_row_group", "plan_blanks", "plan_paginate_rows", "plan_hide", "plan_empty",
            "plan_titles", "plan_footnotes", "plan_after")
  expect_identical(wc_kind_cards("listing"), sort(spec))
  for (fn in spec) expect_true("listing" %in% tflspec:::.tpl_card_kinds(fn), info = fn)
  # (a table's card that is not in the listing's table)
  for (fn in c("plan_cells", "plan_stub", "plan_col_header", "plan_sort")) {
    expect_false("listing" %in% tflspec:::.tpl_card_kinds(fn), info = fn)
  }
})

test_that("SR0150 a figure's content may use the cards of the spec's table: the figure-making cards and the figure functions", {
  makers <- c("ggplot", "ggsurvfit", "ggcuminc")
  t <- tflspec:::.tpl_kinds_table()
  expect_identical(sort(t$creators$figure), sort(makers))
  # (the functions of ggplot2, ggsurvfit and patchwork: examples of the spec's table)
  for (fn in c(makers, "add_censor_mark", "add_confidence_interval", "add_risktable", "geom_point", "labs", "theme"))
    expect_true("figure" %in% tflspec:::.tpl_card_kinds(fn), info = fn)
  # (a table's card is no figure's)
  for (fn in c("table_plan", "plan_cells", "normalize_ard")) expect_false("figure" %in% tflspec:::.tpl_card_kinds(fn), info = fn)
})

# ---- 1-18: the built-in styles --------------------------------------------------------

test_that("SR0068 the built-in styles are the table's: two page styles, a table look and a figure look, all roots, Letter", {
  def <- function(n) tflspec:::.tpl_def(paste0("tflspec_v1/", n))
  pages <- list(
    page_standard = list(left = 0.75, right = 0.75, half_points = 18L),
    page_small = list(left = 0.5, right = 0.5, half_points = 14L))
  for (n in names(pages)) {
    d <- def(n)
    expect_null(d$extends, info = n)
    expect_identical(d$page$rtf_page$paper_size, "letter", info = n)
    expect_identical(d$page$rtf_page$orientation, "landscape", info = n)
    expect_identical(d$page$rtf_page$margin_left_in, pages[[n]]$left, info = n)
    expect_identical(d$page$rtf_page$margin_right_in, pages[[n]]$right, info = n)
    expect_identical(d$page$rtf_style$font, "Courier New", info = n)
    expect_identical(d$page$rtf_style$font_size_half_points, pages[[n]]$half_points, info = n)
    # (the fixed header and footer lines)
    expect_true(length(d$page$header$first) > 0L, info = n)
    expect_true(length(d$page$footer$last) > 0L, info = n)
  }
  st <- def("style_table")
  expect_null(st$extends)
  expect_null(st$page)
  ids <- vapply(st$content, function(it) as.character(it$id), "")
  expect_true(all(c("cells", "stub", "blanks", "columns", "style", "header") %in% ids))
  sf <- def("style_figure")
  expect_null(sf$extends)
  expect_null(sf$page)
  expect_setequal(names(sf$figure_style), c("settings", "colors", "markers"))
})

# ---- 1-6-2: how the chain's values are stacked -----------------------------------------

wc_chain_series <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  s <- file.path(d, "acme_v1")
  dir.create(file.path(s, "templates"), recursive = TRUE)
  writeLines("name: acme_v1", file.path(s, "series.yml"))
  writeLines(c("name: root", "label: Root",
               "page:", "  rtf_page: {paper_size: letter, margin_left_in: 1, margin_right_in: 1}",
               "  titles:", "    '1': {center: Root one}", "    '2': {center: Root two}",
               "  footnotes: [a, b]",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: other_sub, from: ADSL}",
               "analysis:",
               "  - {id: A1, method: continuous, data: adsl_sub, by: [TRT01A], variables: [AGE], statistics: [N]}",
               "  - {id: A2, method: continuous, data: adsl_sub, by: [TRT01A], variables: [AGE], statistics: [N]}",
               "content:", "  - normalize_ard: {}", "  - table_plan: {cols: TRT01A}",
               "  - plan_sort: {keys: [a]}", "    id: sort",
               "  - plan_digits: {}", "    id: digits"),
             file.path(s, "templates", "root.yml"))
  writeLines(c("name: child", "label: Child", "extends: root",
               "page:", "  rtf_page: {margin_left_in: 2}",
               "  titles:", "    '2': {center: Child two}",
               "  footnotes: [c]",
               "data:", "  - {id: adsl_sub, where: AGE > 1}", "  - {id: new_sub, from: ADSL}",
               "analysis:", "  - {id: A2, statistics: [N, mean]}",
               "content:", "  - plan_sort: {keys: [b]}", "    id: sort", "  - plan_hide: {}", "    id: hide"),
             file.path(s, "templates", "child.yml"))
  withr::local_options(tflspec.series_dir = d, .local_envir = env)
  d
}

wc_chain_resolve <- function() {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  writeLines(c("id: R-1", "kind: table", "label: x", "template:", "  name: acme_v1/child"), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

test_that("SR0045 the chain's values are stacked as the table says: a value or list replaces, a map by name, a row by id, a card by id, a page by line number", {
  wc_chain_series()
  o <- wc_chain_resolve()
  # a list replaces (the parent's two footnotes: the child's one)
  expect_identical(o$page$footnotes, "c")
  # a value replaces: the child's label over the parent's
  expect_identical(tflspec:::.tpl_def("acme_v1/child")$label, "Child")
  # a map is stacked by name: the child's margin, the parent's other names
  expect_identical(o$page$rtf_page$margin_left_in, 2L)
  expect_identical(o$page$rtf_page$margin_right_in, 1L)
  expect_identical(o$page$rtf_page$paper_size, "letter")
  # the page by line number: the child's line 2, the parent's line 1
  expect_identical(o$page$titles[["1"]]$center, "Root one")
  expect_identical(o$page$titles[["2"]]$center, "Child two")
  # a data row by id: stacked on the parent's row of the same id, a new id added
  rows <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(names(rows), c("adsl_sub", "other_sub", "new_sub"))
  expect_identical(as.character(rows$adsl_sub$where), "AGE > 1")
  expect_identical(rows$adsl_sub$population, "SAF")
  # an analysis row by id: the child's statistics, the parent's other keys
  an <- stats::setNames(o$ard$analyses, vapply(o$ard$analyses, `[[`, "", "id"))
  expect_identical(as.character(unlist(an$A2$statistics)), c("N", "mean"))
  expect_identical(an$A2$method, "continuous")
  expect_identical(as.character(unlist(an$A1$statistics)), "N")
  # a card by id: replaced in its place; a card of a new id added at the end
  cards <- vapply(o$content, function(it) .schema_fn_name(it$fn), "")
  expect_identical(cards, c("normalize_ard", "table_plan", "plan_sort", "plan_digits", "plan_hide"))
  srt <- o$content[[which(cards == "plan_sort")]]
  expect_identical(as.character(unlist(srt$args$keys)), "b")
})

# ---- 5-7: the cards of package, series and study functions in a report ----------------

wc_fns_study <- function(env = parent.frame(), report = character()) {
  root <- withr::local_tempdir(.local_envir = env)
  d <- as_study(root)
  sd <- file.path(d, "spec", "series")
  dir.create(sd, recursive = TRUE, showWarnings = FALSE)
  file.copy(test_path("fixtures", "series-fns", "demo_v1"), sd, recursive = TRUE)
  file.copy(file.path(tfl_series_dir("tflspec_v1"), "templates", "page_standard.yml"), file.path(sd, "demo_v1", "templates"))
  for (f in c("options.yml", "ard_methods.yml", "ard_statistics.yml", "code_templates.yml", "setup_code.yml")) {
    if (!file.exists(file.path(sd, "demo_v1", f))) file.copy(file.path(tfl_series_dir("tflspec_v1"), f), file.path(sd, "demo_v1"))
  }
  unlink(file.path(sd, "tflspec_v1"), recursive = TRUE)
  writeLines(c("id: F-DEMO", "label: a fictional figure", "kind: figure", "template:",
               "  name: demo_v1/demo_fig", report),
             file.path(d, "spec", "outputs", "F-DEMO.yml"))
  d
}

test_that("SR0871 a report adds the cards of a package's function, a series' function and a study's function, and all three run", {
  skip_if_not_installed("ggplot2")
  skip_on_cran()
  d <- wc_fns_study(report = c("content:", "  - labs: {title: A package's title}",
                               "  - wc_study_theme: {}"))
  st <- tfl_read_study_spec(d)
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "F-DEMO.yml")), st)
  cards <- vapply(o$content, function(it) .schema_fn_name(it$fn), "")
  expect_true(all(c("demo_curves", "labs", "wc_study_theme") %in% cards))
  # (the series' function sourced where the program runs; the study's own function there too)
  source(file.path(d, "spec", "series", "demo_v1", "R", "demo_curves.R"), local = globalenv())
  assign("wc_study_theme", function() ggplot2::theme(legend.position = "bottom"), envir = globalenv())
  withr::defer(rm(list = c("demo_curves", "wc_study_theme"), envir = globalenv()))
  p <- suppressMessages(suppressWarnings(tfl_content_run(o, list(adtte = adtte, adtte_sub = adtte), study = st)))
  expect_s3_class(p, "ggplot")
  # (the series' function made the curve, the package's labs() the title, the study's function the theme)
  expect_true(any(vapply(p$layers, function(l) inherits(l$stat, "StatEcdf"), NA)))
  expect_identical(p$labels$title, "A package's title")
  expect_identical(p$theme$legend.position, "bottom")
})

# ---- 1-9: which column header is used ------------------------------------------------

test_that("SR1407 the header is the report's when it fits, else the template's default when it fits, else the automatic one", {
  skip_on_cran()
  st <- withr::local_tempdir("hdr")
  writeLines(c("spec_version: 3", "study_id: STUDY-HD"), file.path(st, "study.yml"))
  copy_series_templates(st, "tflspec_v1/t_shift")
  f <- list.files(st, "^t_shift[.]yml$", recursive = TRUE, full.names = TRUE)
  writeLines(c("name: with_default", "extends: t_shift", "params:", "  col_header:", "    default:",
               "      - {line: '1', cols: row_label, text: Template}",
               "      - {line: '1', cols: .values, span: TRT01A, text: \"{col1}\"}",
               "      - {line: '2', cols: .values, span: each, text: \"{col}\"}"),
             file.path(dirname(f), "with_default.yml"))
  rep <- function(name, ...) tfl_output("T-1", "table", study = st, template = list(
    name = paste0("tflspec_v1/", name), population = "SAF", by = "TRT01A", ...))
  words <- function(r) {
    o <- tfl_template_resolve(r, study = st)
    for (it in unclass(o)[["content"]]) {
      h <- unclass(it)[["args"]][["header"]]
      if (!is.null(h) && identical(unclass(it)[["fn"]], "plan_col_header")) return(unlist(h))
    }
  }
  own <- list(list(line = "1", cols = "row_label", text = "Report"),
              list(line = "1", cols = ".values", span = "TRT01A", text = "{col1}"),
              list(line = "2", cols = ".values", span = "each", text = "{col}"))
  # the report's header first: over the template's default
  expect_true("Report" %in% words(rep("with_default", col_header = own)))
  expect_false("Template" %in% words(rep("with_default", col_header = own)))
  # none in the report: the template's default
  expect_true("Template" %in% words(rep("with_default")))
  # neither: the automatic one
  w <- words(rep("t_shift"))
  expect_false(any(c("Report", "Template") %in% w))
  auto <- unlist(tfl_col_header_auto(rep("t_shift"), study = st)$text)
  auto <- auto[!is.na(auto)]
  expect_gt(length(auto), 0L)
  expect_true(all(auto %in% w))
  # a report header that does not fit the columns stops
  bad <- list(list(line = "1", cols = ".values", text = "x"))
  expect_error(tfl_template_resolve(rep("with_default", col_header = bad), study = st))
})

# ---- 5-11: what the check says ---------------------------------------------------------

wc_nsub_study <- function(where = NA_character_, derive = NA_character_, by = c("TRT01A", "PARAMCD", "AVISIT"),
                          env = parent.frame()) {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- tflspec:::.ai_chr(tflspec::adsl)
  lb <- tflspec:::.ai_chr(tflspec::adlb)
  lb <- lb[lb$PARAMCD %in% "ALT", , drop = FALSE]
  lb$ANL01FL <- "Y"
  k <- which(lb$SAFFL %in% "Y" & lb$AVISIT %in% "CYCLE 2 DAY 1")[1L]
  rt <- lb[k, , drop = FALSE]
  rt$ANL01FL <- ""
  lb <- rbind(lb, rt)
  haven::write_xpt(sl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(lb, file.path(d, "adam", "adlb.xpt"))
  .test_study_init(d, adam = "adam", study_id = "NS-2")
  copy_series_templates(d, series = "tflspec_v1")
  dat <- list(id = "adlb_alt", from = "ADLB", population = "SAF")
  if (!is.na(where)) dat$where <- where
  if (!is.na(derive)) dat$derive <- derive
  o <- tfl_set_report_set(spec_output("table", "T-LB", label = "ALT",
    ard = list(analysis_data = list(dat),
               analyses = list(list(id = "VALUE", method = "continuous", data = "adlb_alt",
                                    by = by, variables = "AVAL"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-LB.yml"))
  list(dir = d, adam = list(ADSL = sl, ADLB = lb), retest = rt)
}

wc_nsub_rows <- function(s) {
  p <- tfl_check_spec(s$dir, "T-LB", adam = s$adam)
  p[grepl("n counts records", p$message, fixed = TRUE), , drop = FALSE]
}

test_that("SR1212 the warning is not limited to a visit: repeated records in the groups of a period or a number variable warn too", {
  # (a period the data row's derive makes, records repeated in it)
  s <- wc_nsub_study(where = "ANL01FL == \"Y\"",
                     derive = "PERIOD = ifelse(AVISITN <= 0, \"BASE\", \"ON\")", by = c("TRT01A", "PARAMCD", "PERIOD"))
  w <- wc_nsub_rows(s)
  expect_identical(nrow(w), 1L)
  expect_identical(w$level, "warning")
  expect_match(w$message, "PERIOD=ON has [0-9]+ records of [0-9]+ subjects")
  expect_no_match(w$message, "AVISIT=", fixed = TRUE)
  # (a number variable of the visit, with the retest unflagged)
  s2 <- wc_nsub_study(by = c("TRT01A", "PARAMCD", "AVISITN"))
  w2 <- wc_nsub_rows(s2)
  expect_identical(nrow(w2), 1L)
  expect_identical(w2$level, "warning")
  expect_match(w2$message, "AVISITN=", fixed = TRUE)
})

test_that("SR1213 the message states the facts: the groups hit, one example with its records and subjects, the subject and group variables, and the places to check", {
  s <- wc_nsub_study()
  w <- wc_nsub_rows(s)
  expect_identical(nrow(w), 1L)
  msg <- w$message
  # the number of the groups hit, of all
  expect_match(msg, "in 1 of [0-9]+ groups")
  # one example: the group's values, its records and its subjects
  expect_match(msg, "e[.]g[.] TRT01A=.*PARAMCD=ALT.*AVISIT=CYCLE 2 DAY 1 has [0-9]+ records of [0-9]+ subjects")
  # the subject variable and the group variables the count used
  expect_match(msg, "subject: USUBJID; groups: TRT01A, PARAMCD, AVISIT", fixed = TRUE)
  # the places to check, listed
  for (p in c("the subject variable", "the group variables", "the data row's where", "duplicates in the data")) {
    expect_match(msg, p, fixed = TRUE)
  }
  # no cause decided: nothing says "because" or names one variable as the answer
  expect_no_match(msg, "because|caused by|the cause is|should be", ignore.case = TRUE)
})

# ---- 4-3-5-1: planned levels in the generated program --------------------------------

test_that("SR1389 a planned level nobody has is a 0 row in the generated ARD program, equal to the package's own build", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "LV-1"))
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_output("T-LV", "table", label = "x", template = list(name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A", categorical = "SEX"), codelists = list(SEX = list(list(value = "F", label = "Female"),
                                                      list(value = "M", label = "Male"),
                                                      list(value = "U", label = "Unknown"))))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-LV.yml"))
  st <- tfl_read_study_spec(d)
  built <- as.data.frame(suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-LV", save = FALSE)))
  lv <- function(a) {
    k <- a$variable %in% "SEX" & a$stat_name %in% "n"
    stats::setNames(as.integer(unlist(a$stat[k])),
                    paste(vapply(a$variable_level[k], function(v) as.character(unlist(v))[1L], ""),
                          vapply(a$group1_level[k], function(v) as.character(unlist(v))[1L], ""), sep = "@"))
  }
  b <- lv(built)
  expect_true(all(b[grepl("^U@", names(b))] == 0L))
  expect_gt(sum(grepl("^U@", names(b))), 0L)
  # the program as written, run in the study folder on the example data
  code <- tfl_ard_code(st, "T-LV", save = FALSE)
  env <- new.env(parent = globalenv())
  wd <- setwd(d)
  on.exit(setwd(wd), add = TRUE)
  eval(parse(text = tfl_helpers_code()), env)
  keep <- options(rtfreporter.rounding = getOption("rtfreporter.rounding"), cards.round_type = getOption("cards.round_type"))
  on.exit(options(keep), add = TRUE)
  setup <- tfl_study_setup_code(st)
  suppressMessages(suppressWarnings(eval(parse(text = c(setup, code)), env)))
  ran <- get("ard", envir = env)
  expect_identical(lv(as.data.frame(ran))[names(b)], b)
})

# ---- 1-3: a series as an installed package -------------------------------------------

test_that("SR0293 a series made a package is installed, and its series is found there and read", {
  skip_on_cran()
  root <- withr::local_tempdir()
  pkg <- file.path(root, "wcseries")
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  dir.create(file.path(pkg, "inst", "series", "wc_v1", "templates"), recursive = TRUE)
  writeLines(c("Package: wcseries", "Title: A Test Series", "Version: 0.0.1", "Description: A series of one template.",
               "License: MIT + file LICENSE", "Encoding: UTF-8"), file.path(pkg, "DESCRIPTION"))
  writeLines(c("YEAR: 2026", "COPYRIGHT HOLDER: Test"), file.path(pkg, "LICENSE"))
  writeLines("", file.path(pkg, "NAMESPACE"))
  writeLines("wc_fn <- function() 1", file.path(pkg, "R", "fn.R"))
  writeLines(c("name: wc_v1", "label: A test series", "values:", "  population_safety: SAF"),
             file.path(pkg, "inst", "series", "wc_v1", "series.yml"))
  writeLines(c("name: one", "label: One", "params:", "  by: {type: column, default: TRT01A}"),
             file.path(pkg, "inst", "series", "wc_v1", "templates", "one.yml"))
  lib <- file.path(root, "lib")
  dir.create(lib)
  t0 <- Sys.time()
  out <- suppressWarnings(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-test-load", paste0("--library=", lib), pkg),
                                  stdout = TRUE, stderr = TRUE))
  expect_identical(attr(out, "status") %||% 0L, 0L)
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 60)
  withr::local_libpaths(lib, action = "prefix")
  withr::local_options(tflspec.series_packages = "wcseries", tflspec.series_dir = NULL)
  dir <- tfl_series_dir("wc_v1")
  expect_true(startsWith(normalizePath(dir), normalizePath(lib)))
  expect_true(file.exists(file.path(dir, "templates", "one.yml")))
  expect_identical(tfl_series_read("wc_v1")$name, "wc_v1")
})
