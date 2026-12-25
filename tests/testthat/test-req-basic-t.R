# Small tests of chapter 3 requirements (series tflspec_v1) whose first test
# proved less than the row says: one test a row, its SR number in the title.
# Fictional data (the package's sample ADSL) only.

rbt_dir <- function() tfl_series_dir("tflspec_v1")

# a fictional study with the sample ADSL and the series copied in
rbt_study <- function(env = parent.frame()) {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "RBT-1"))
  suppressMessages(copy_series_templates(d, series = "tflspec_v1"))
  d
}
rbt_check <- function(d, id, lines) {
  writeLines(c(paste0("id: ", id), "kind: table", "label: A table", lines),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  tfl_check_spec(d, output_id = id, adam = FALSE)
}

test_that("SR0324 the series' code lists SEX, AGEGR1, RACE and ETHNIC hold the values of the sample's ADSL, each with a label", {
  cl <- tflspec:::.series_read_yaml(file.path(rbt_dir(), "series.yml"))$codelists
  expect_setequal(names(cl), c("SEX", "AGEGR1", "RACE", "ETHNIC"))
  for (v in names(cl)) {
    codes <- vapply(cl[[v]], `[[`, "", "value")
    labs <- vapply(cl[[v]], `[[`, "", "label")
    expect_false(anyDuplicated(codes) > 0L, info = v)
    expect_true(all(nzchar(labs)), info = v)
    # every value the data has is a code of the list
    expect_true(all(unique(as.character(tflspec::adsl[[v]])) %in% codes), info = v)
  }
  # the two lists the data has in full: the same values, in the data's coding
  expect_setequal(vapply(cl$SEX, `[[`, "", "value"), unique(as.character(tflspec::adsl$SEX)))
  expect_setequal(vapply(cl$AGEGR1, `[[`, "", "value"), unique(as.character(tflspec::adsl$AGEGR1)))
})

test_that("SR0678 a template's argument that does not write `default: !series` does not get the series' value, the one that writes it does", {
  root <- withr::local_tempdir()
  file.copy(system.file("series", "tflspec_v1", package = "tflspec"), root, recursive = TRUE)
  tp <- file.path(root, "tflspec_v1", "templates")
  km <- readLines(file.path(tp, "f_km_fn.yml"), encoding = "UTF-8")
  expect_true("    default: !series time_unit" %in% km)
  writeLines(sub("^name: f_km_fn", "name: km_plain", sub("    default: !series time_unit", "    default: days", km, fixed = TRUE)),
             file.path(tp, "km_plain.yml"))
  writeLines(sub("^name: f_km_fn", "name: km_series", km), file.path(tp, "km_series.yml"))
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"))
  unit <- function(nm) {
    f <- withr::local_tempfile(fileext = ".yml")
    writeLines(c("id: F-1", "kind: figure", "label: KM", "template:", paste0("  name: tflspec_v1/", nm),
                 "  population: FAS", "  param: OS", "  by: TRT01A"), f)
    attr(tfl_template_resolve(tflspec:::.series_read_yaml(f), study = list(settings = list())), "args")$time_unit
  }
  sv <- tflspec:::.series_read_yaml(file.path(root, "tflspec_v1", "series.yml"))$values$time_unit
  expect_identical(sv, "months")
  expect_identical(unit("km_series"), "months")
  expect_identical(unit("km_plain"), "days")
})

test_that("SR0700 a template's `extends: [page_small, style_table]` takes the page of the first and the cards of the second", {
  root <- withr::local_tempdir()
  file.copy(system.file("series", "tflspec_v1", package = "tflspec"), root, recursive = TRUE)
  writeLines(c("name: small_table", "extends: [page_small, style_table]"),
             file.path(root, "tflspec_v1", "templates", "small_table.yml"))
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"))
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "label: A table", "template:", "  name: tflspec_v1/small_table",
               "content:", "  - plan_cells: {categorical: '{n}'}"), f)
  o <- tfl_template_resolve(tflspec:::.series_read_yaml(f), study = list(settings = list()))
  expect_identical(o$page$rtf_page$margin_left_in, 0.5)
  cards <- vapply(o$content, function(it) tflspec:::.schema_fn_name(it$fn), "")
  expect_true(all(c("plan_stub", "plan_blanks", "plan_columns", "plan_col_header") %in% cards))
})

test_that("SR0728 tfl_check_spec() reports a table that inherits a template's figure_style: as an error", {
  d <- rbt_study()
  p <- rbt_check(d, "X-1", c("template:", "  name: [tflspec_v1/page_standard, tflspec_v1/style_figure]",
                             "content:", "  - plan_cells: {categorical: '{n}'}"))
  e <- p[p$level == "error", ]
  expect_identical(nrow(e), 1L)
  expect_match(e$message, "the report is a table, and its template tflspec_v1/page_standard+style_figure makes a figure", fixed = TRUE)
  expect_match(e$message, "figure_style: (figure)", fixed = TRUE)
})

test_that("SR1400 tfl_check_spec() notes a default col_header of a template that does not fit the report's columns, and the automatic header is used", {
  d <- rbt_study()
  f <- list.files(d, "^t_shift[.]yml$", recursive = TRUE, full.names = TRUE)
  writeLines(c("name: one", "extends: t_shift", "params:", "  col_header:", "    default:",
               "      - {line: '1', cols: row_label, text: Own}",
               "      - {line: '1', cols: .values, span: TRT01A, text: \"{col1}\"}",
               "      - {line: '2', cols: .values, span: each, text: \"{col}\"}"),
             file.path(dirname(f), "one.yml"))
  fits <- rbt_check(d, "T-1", c("template:", "  name: tflspec_v1/one", "  population: SAF", "  by: TRT01A"))
  expect_false(any(grepl("col_header", fits$message)))
  p <- rbt_check(d, "T-2", c("template:", "  name: tflspec_v1/one", "  population: SAF", "  by: [TRT01A, SEX]"))
  n <- p[grepl("col_header", p$message), ]
  expect_identical(n$level, "note")
  expect_match(n$message, "has no line for SEX, so the report gets the automatic header", fixed = TRUE)
})

# a report of a template, resolved with no study and no data; `args` the
# lines under `template:` after its name, `top` the report's own lines
rbt_resolve <- function(name, args = character(), top = character(), kind = "table") {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  writeLines(c("id: R-1", paste0("kind: ", kind), "label: A report", "template:",
               paste0("  name: tflspec_v1/", name), paste0("  ", args), top), f)
  tfl_template_resolve(tflspec:::.series_read_yaml(f), study = list(settings = list()))
}
rbt_cards <- function(o) vapply(o$content, function(it) tflspec:::.schema_fn_name(it$fn), "")
# a study of the sample datasets `ds`, a report written to it, its ARD and RTF
rbt_data_study <- function(ds, env = parent.frame()) {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in ds) haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "RBT-2"))
  suppressMessages(copy_series_templates(d, series = "tflspec_v1"))
  d
}
rbt_run <- function(d, id, lines, rtf = TRUE) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(lines, f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- as.data.frame(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE)))
  list(ard = ard, rtf = if (rtf) suppressWarnings(suppressMessages(tfl_run_output(id, dir = d))))
}

test_that("SR0714 style_table's values are the table of the spec: 0 and the count cell, `-`, the stub, the blank rows, the widths, the alignment, the header's two lines", {
  s <- tflspec:::.series_read_yaml(file.path(rbt_dir(), "templates", "style_table.yml"))
  ids <- vapply(s$content, `[[`, "", "id")
  card <- function(id) s$content[[match(id, ids)]][[2L]]
  cells <- card("cells")
  expect_length(cells$categorical, 2L)
  expect_match(as.character(cells$categorical[[1L]]), "n == 0 ~ '0'", fixed = TRUE)
  expect_match(as.character(cells$categorical[[2L]]), "count_cell", fixed = TRUE)
  expect_identical(cells$na, "-")
  expect_identical(card("stub")[c("name", "heading", "before")], list(name = "row_label", heading = "", before = TRUE))
  expect_identical(card("blanks")[c("where", "first", "last", "counted")],
                   list(where = "between_groups", first = TRUE, last = TRUE, counted = TRUE))
  expect_identical(card("columns")$widths, list(row_label = 40L, .values = 18L))
  expect_identical(card("style"), list(align_count_pct = TRUE))
  h <- card("header")$header
  key <- function(l) paste(l$line, l$cols, l$span %||% "", l$text %||% "", sep = "|")
  expect_identical(vapply(h, key, ""), c("1|row_label||", "1|.values|each|{col}", "2|row_label||Characteristic", "2|.values|each|(N={n})"))
  # the count cell a report resolves to is the series' value: 12 (34.5), the % a number
  o <- rbt_resolve("t_summary", c("population: SAF", "by: [TRT01A]", "categorical: [SEX]"))
  cs <- o$content[[match("plan_cells", rbt_cards(o))]]$args$categorical
  expect_identical(as.character(unlist(cs))[2L], tflspec:::.series_read_yaml(file.path(rbt_dir(), "series.yml"))$values$count_cell)
})

test_that("SR0738 t_summary: the Total column is a card placed last when total is true, and is not there when it is false; the printed Total follows the arms", {
  off <- rbt_resolve("t_summary", c("population: SAF", "by: [TRT01A]", "categorical: [SEX]"))
  expect_false("plan_total" %in% rbt_cards(off))
  on <- rbt_resolve("t_summary", c("population: SAF", "by: [TRT01A]", "categorical: [SEX]", "total: true"))
  tot <- on$content[[match("plan_total", rbt_cards(on))]]$args
  expect_identical(tot$position, "last")
  d <- rbt_data_study("adsl")
  rep <- function(id, total) c(paste0("id: ", id), "kind: table", "label: Demographics", "template:",
                              "  name: tflspec_v1/t_summary", "  population: SAF", "  by: [TRT01A]",
                              "  categorical: [SEX]", paste0("  total: ", total))
  # the first row of the header: the arms' names (cells of one row), where Total stands
  hdr <- function(f) {
    txt <- readLines(f, warn = FALSE)
    row <- txt[grep("Drug X", txt, fixed = TRUE)[1L]]
    at <- vapply(c("Drug X", "Control", "Total"), function(a) regexpr(a, row, fixed = TRUE)[[1L]], 1L)
    names(sort(at[at > 0L]))
  }
  r1 <- rbt_run(d, "S-1", rep("S-1", "true"))
  expect_identical(hdr(r1$rtf), c("Drug X", "Control", "Total"))
  r0 <- rbt_run(d, "S-2", rep("S-2", "false"))
  expect_identical(hdr(r0$rtf), c("Drug X", "Control"))
})

rbt_shift <- c("population: SAF", "by: [TRT01A]", "from: ADLB", "baseline: BNRIND", "post: ANRIND")

test_that("SR0772 t_shift: one page a parameter (plan_paginate_group), no max_rows, and the page's heading is the last line of the title", {
  o <- rbt_resolve("t_shift", rbt_shift)
  expect_true("plan_paginate_group" %in% rbt_cards(o))
  expect_false("plan_paginate_rows" %in% rbt_cards(o))
  pg <- o$content[[match("plan_paginate_group", rbt_cards(o))]]$args
  expect_identical(pg$col, "param")
  expect_identical(pg$heading_at, "title")
  expect_false("max_rows" %in% tfl_arg_defs(template = "tflspec_v1/t_shift")$name)
  d <- rbt_data_study(c("adsl", "adlb"))
  r <- rbt_run(d, "S-1", c("id: S-1", "kind: table", "label: Shift from baseline", "template:",
                           "  name: tflspec_v1/t_shift", paste0("  ", rbt_shift),
                           "data:", "  - id: rec_sub",
                           "    where: !r PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\" & AVISIT != \"WORST POST-BASELINE\""))
  txt <- readLines(r$rtf, warn = FALSE)
  for (p in c("ALT", "HGB")) {
    i <- grep(paste0("Parameter: ", p), txt, fixed = TRUE)
    expect_length(i, 1L)
    # the table starts on the very next line: the heading is the last line before it
    expect_match(txt[i + 1L], "^\\\\trowd")
    expect_false(grepl("^\\\\trowd", txt[i - 1L]) && grepl("\\\\par", txt[i - 1L]))
  }
})

test_that("SR0778 t_shift: where and subject_where default to none, each narrows its own row when written", {
  o <- rbt_resolve("t_shift", rbt_shift)
  rows <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_null(rows$adsl_sub$where)
  expect_null(rows$rec_sub$where)
  dflt <- tfl_arg_defs(template = "tflspec_v1/t_shift")
  for (a in c("where", "subject_where")) expect_false(isTRUE(dflt$required[dflt$name == a]), info = a)
  o <- rbt_resolve("t_shift", c(rbt_shift, "where: !r AVISIT == 'WEEK 2'", "subject_where: !r SEX == 'F'"))
  rows <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(as.character(rows$adsl_sub$where), "SEX == 'F'")
  expect_identical(as.character(rows$rec_sub$where), "AVISIT == 'WEEK 2'")
})

test_that("SR1358 t_shift: empty_text empty leaves no plan_empty card, a sentence leaves one", {
  expect_false("plan_empty" %in% rbt_cards(rbt_resolve("t_shift", c(rbt_shift, "empty_text: ''"))))
  o <- rbt_resolve("t_shift", c(rbt_shift, "empty_text: No records"))
  expect_identical(o$content[[match("plan_empty", rbt_cards(o))]]$args$text, "No records")
  expect_true("plan_empty" %in% rbt_cards(rbt_resolve("t_shift", rbt_shift)))
})

test_that("SR1360 t_by_visit, t_listing_summary and t_pk_conc: empty_text empty leaves no plan_empty card, a sentence leaves one", {
  tpls <- list(t_by_visit = c("population: SAF", "by: [TRT01A]", "from: ADLB", "param: [ALT]"),
               t_listing_summary = c("population: SAF", "from: ADLB", "by: [TRT01A]", "across: PARAMCD"),
               t_pk_conc = c("population: SAF", "from: ADLB", "by: [TRT01A]", "across: AVISIT"))
  for (nm in names(tpls)) {
    expect_false("plan_empty" %in% rbt_cards(rbt_resolve(nm, c(tpls[[nm]], "empty_text: ''"))), info = nm)
    o <- rbt_resolve(nm, c(tpls[[nm]], "empty_text: No records"))
    expect_true("plan_empty" %in% rbt_cards(o), info = nm)
    expect_identical(o$content[[match("plan_empty", rbt_cards(o))]]$args$text, "No records", info = nm)
  }
})
