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

rbt_km <- c("population: FAS", "param: OS", "by: TRT01A")
rbt_km_o <- function(...) rbt_resolve("f_km", c(rbt_km, ...), kind = "figure")
rbt_card <- function(o, id) {
  hit <- which(vapply(o$content, function(it) identical(it$id, id), NA))
  if (length(hit)) o$content[[hit[[1L]]]]$args
}
rbt_has <- function(o, id) any(vapply(o$content, function(it) identical(it$id, id), NA))

test_that("SR0816 f_km's parts are cards only when asked for: the censor marks, the risk table, the line types, the colours, the legend's frame, the legend's title", {
  o <- rbt_km_o()
  # on by default
  for (id in c("censor", "risktable")) expect_true(rbt_has(o, id), info = id)
  # off by default
  for (id in c("band", "median", "linetype", "colour", "fill", "legend_box")) expect_false(rbt_has(o, id), info = id)
  expect_null(rbt_card(o, "labels")$colour)
  # the censor marks and the risk table switched off leave no card
  off <- rbt_km_o("censor_mark: false", "risktable: false")
  expect_false(any(c("censor", "risktable") %in% vapply(off$content, function(it) it$id %||% "", "")))
  expect_false("add_risktable" %in% rbt_cards(off))
  # line types and colours, by group, make their scales (the palette's cards go)
  o <- rbt_km_o("linetypes: {Drug X: solid, Control: dashed}", "colours: {Drug X: red, Control: blue}")
  for (id in c("linetype", "colour", "fill")) expect_true(rbt_has(o, id), info = id)
  expect_false(rbt_has(o, "palette_colour"))
  # the legend's frame: a theme card only for a legend inside the panel
  inside <- rbt_km_o("legend_position: inside")
  expect_identical(names(rbt_card(inside, "legend_box")), "legend.background")
  for (pos in c("bottom", "right", "top", "none")) {
    expect_false(rbt_has(rbt_km_o(paste0("legend_position: ", pos)), "legend_box"), info = pos)
  }
  # the title: only when given
  expect_identical(rbt_card(rbt_km_o("legend_title: Arm"), "labels")$colour, "Arm")
})

test_that("SR0818 f_km's headings: the x's from the unit, the y's from y_type, each replaced by x_label and y_label", {
  lab <- function(...) unlist(rbt_card(rbt_km_o(...), "labels")[c("x", "y")])
  expect_identical(lab(), c(x = "Time (Months)", y = "Survival Probability"))
  expect_identical(lab("time_unit: weeks")[["x"]], "Time (Weeks)")
  expect_identical(lab("time_unit: days")[["x"]], "Time (Days)")
  expect_identical(lab("y_type: risk")[["y"]], "Cumulative Probability")
  expect_identical(lab("y_type: survival")[["y"]], "Survival Probability")
  expect_identical(lab("x_label: Days on study", "y_label: Prob"), c(x = "Days on study", y = "Prob"))
  expect_identical(lab("y_type: risk", "y_label: Own")[["y"]], "Own")
})

test_that("SR1258 f_km's risk table heading is risktable_labels, the series' value by default, `Number of Patients at Risk` for n.risk", {
  head <- function(o) rbt_card(o, "risktable")$stats_label
  expect_identical(head(rbt_km_o()), "Number of Patients at Risk")
  expect_identical(head(rbt_km_o("risktable_labels: {n.risk: At risk}")), "At risk")
  # the series' own value is the default: a copy of the series with another heading
  root <- withr::local_tempdir()
  file.copy(system.file("series", "tflspec_v1", package = "tflspec"), root, recursive = TRUE)
  f <- file.path(root, "tflspec_v1", "series.yml")
  y <- readLines(f, encoding = "UTF-8")
  expect_true(any(grepl("Number of Patients at Risk", y, fixed = TRUE)))
  writeLines(sub("Number of Patients at Risk", "Subjects at risk", y, fixed = TRUE), f)
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"))
  expect_identical(head(rbt_km_o()), "Subjects at risk")
})

test_that("SR0938 f_km's summary rows: KM (km, probs 0.5), EVENTS (dichotomous, censor value 0), COX (coxph, exponentiated, no strata) and LOGRANK (logrank), not stratified by default", {
  o <- rbt_km_o("summary_stats: [n, median_ci, hr_ci, pvalue]", "ref_group: Placebo")
  an <- stats::setNames(o$ard$analyses, vapply(o$ard$analyses, `[[`, "", "id"))
  args <- function(id) paste(as.character(an[[id]]$args), collapse = " ")
  expect_identical(an$KM$method, "km")
  expect_match(args("KM"), "probs = 0.5", fixed = TRUE)
  expect_identical(an$EVENTS$method, "dichotomous")
  expect_match(args("EVENTS"), "value = list(CNSR = 0)", fixed = TRUE)
  expect_identical(an$COX$method, "regression")
  expect_match(args("COX"), "method = \"coxph\"", fixed = TRUE)
  expect_match(args("COX"), "exponentiate = TRUE", fixed = TRUE)
  expect_identical(an$LOGRANK$method, "logrank")
  for (id in c("KM", "EVENTS", "COX", "LOGRANK")) {
    expect_false(grepl("strata", paste(args(id), as.character(an[[id]]$variables), collapse = " "), fixed = TRUE), info = id)
  }
  # COX only with a ratio asked for, LOGRANK only with the p-value
  o <- rbt_km_o("summary_stats: [n, median_ci]")
  expect_identical(setdiff(vapply(o$ard$analyses, `[[`, "", "id"), "km_fit"), c("KM", "EVENTS"))
})

test_that("SR1444 t_response defines subject_from, where, subject_where, conf_level, labels, count_cell, col_header and max_rows as t_survival does", {
  rs <- tfl_arg_defs(template = "tflspec_v1/t_response")
  sv <- tfl_arg_defs(template = "tflspec_v1/t_survival")
  same <- c("subject_from", "where", "subject_where", "conf_level", "labels", "count_cell", "col_header", "max_rows")
  expect_true(all(same %in% rs$name))
  expect_true(all(same %in% sv$name))
  # the words that say what the argument is for may differ with the table; its kind, input, default,
  # tier, step and the rest may not
  cols <- setdiff(names(rs), c("description", "help_en", "help_ja", "label_en", "label_ja"))
  for (p in same) {
    # (`where` names the columns of its own table's records: adrs_sub, adtte_sub)
    use <- if (p == "where") setdiff(cols, "choices") else cols
    expect_identical(rs[rs$name == p, use], sv[sv$name == p, use], info = p, ignore_attr = TRUE)
  }
})

test_that("SR0846 sample_dm_fn's program calls two functions, sample_dm_ard_rows() for the analysis and sample_dm_table() for the table, and their bodies are the series' R/ files", {
  for (fn in c("sample_dm_ard_rows", "sample_dm_table")) {
    f <- file.path(rbt_dir(), "R", paste0(fn, ".R"))
    expect_true(file.exists(f), info = fn)
    expect_true(any(grepl(paste0("^", fn, " <- function"), readLines(f, warn = FALSE))), info = fn)
  }
  o <- rbt_resolve("sample_dm_fn", c("population: SAF", "by: TRT01A"))
  an <- stats::setNames(o$ard$analyses, vapply(o$ard$analyses, `[[`, "", "id"))
  # the analysis: the headings' N is the package's own method, the rest one function
  expect_identical(vapply(o$ard$analyses, `[[`, "", "method"), c("categorical", "sample_dm_ard_rows"))
  # the content: one call of the series' function, none of table_plan()
  code <- paste(tfl_content_code(o), collapse = "\n")
  expect_identical(lengths(regmatches(code, gregexpr("sample_dm_table\\(", code))), 1L)
  expect_false(grepl("table_plan(", code, fixed = TRUE))
  # the function's name is the only one of the series that the code names
  called <- unique(sub("\\($", "", unlist(regmatches(code, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*\\(", code)))))
  expect_identical(intersect(called, sub("[.]R$", "", list.files(file.path(rbt_dir(), "R")))), "sample_dm_table")
})

test_that("SR0930 t_dm_baseline's value_labels default is the study's code lists SEX, AGEGR1, RACE and ETHNIC, only those of the table's variables", {
  kid <- tfl_arg_defs(template = "tflspec_v1/t_dm_baseline")
  vl <- unclass(kid$default[[match("value_labels", kid$name)]])
  expect_identical(names(vl), c("SEX", "AGEGR1", "RACE", "ETHNIC"))
  for (n in names(vl)) expect_identical(vl[[n]]$value, paste0("study$codelists$", n), info = n)
  d <- rbt_study()
  labelled <- function(id, vars) {
    writeLines(c(paste0("id: ", id), "kind: table", "label: Demographics", "template:",
                 "  name: tflspec_v1/t_dm_baseline", "  population: SAF", "  by: TRT01A",
                 "  continuous: [AGE]", paste0("  categorical: [", paste(vars, collapse = ", "), "]")),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
    st <- tfl_read_study_spec(d)
    ro <- tfl_resolve_output(tfl_read_outputs(d)[[id]], st)
    lab <- Filter(function(it) identical(it$fn, "plan_labels"), ro$content)
    if (length(lab)) names(lab[[1L]]$args) else character()
  }
  # the study has the four lists (the series' own): the ones of the table's variables stay
  expect_setequal(labelled("L-1", c("SEX", "RACE", "AGEGR1", "ETHNIC")), c("SEX", "AGEGR1", "RACE", "ETHNIC"))
  expect_setequal(labelled("L-2", c("SEX", "RACE")), c("SEX", "RACE"))
})

test_that("SR0932 t_summary and so t_dm_baseline have no default for the report number, the title, continuous and categorical", {
  m <- tfl_arg_defs(template = "tflspec_v1/t_summary")
  for (p in c("continuous", "categorical")) {
    expect_null(unlist(m$default[[match(p, m$name)]]), info = p)
    expect_false(m$required[m$name == p], info = p)
  }
  expect_false(any(grepl("title|number|report_id|^id$", m$name)))
  y <- tflspec:::.series_read_yaml(file.path(rbt_dir(), "templates", "t_summary.yml"))
  expect_false(any(c("id", "title", "number", "titles") %in% names(y)))
  expect_null(y$page$titles)
})

test_that("SR1280 t_hierarchy: its first row (any_row) is printed; the subjects-with-a-record row of the ARD is not", {
  d <- rbt_data_study(c("adsl", "adae"))
  h <- rbt_run(d, "H-1280", c("id: H-1280", "kind: table", "label: Records by hierarchy",
    "codelists:", "  TRT01A:", "    - value: Drug X", "    - value: Control",
    "template:", "  name: tflspec_v1/t_hierarchy", "  population: SAF", "  from: ADAE", "  by: [TRT01A]",
    "  hierarchy: [AEBODSYS, AEDECOD]", "  any_row_label: Any record row",
    "data:", "  - id: rec_sub", "    where: !r TRTEMFL == \"Y\""))
  txt <- paste(readLines(h$rtf, warn = FALSE), collapse = "\n")
  # (the table does not print the row of the subjects with a record)
  expect_false(grepl("ANY_RECORD", txt, fixed = TRUE))
  expect_false(grepl("Subjects with a record", txt, fixed = TRUE))
  # (the exception: the hierarchy's first row is printed, under its own label)
  expect_true(grepl("Any record row", txt, fixed = TRUE))
})

# the cells of the table's rows as text (the RTF: `\\cell` ends each, its text after `\\ri0 `)
rbt_rows <- function(f) {
  t <- paste(readLines(f, warn = FALSE), collapse = "\n")
  lapply(strsplit(t, "\\row", fixed = TRUE)[[1L]], function(r) {
    x <- strsplit(r, "\\cell", fixed = TRUE)[[1L]]
    x <- x[grepl("\\ri0", x, fixed = TRUE)]
    trimws(gsub("\\u160?", " ", sub("^.*\\\\ri0 ?", "", x), fixed = TRUE))
  })
}
rbt_hier <- function(id, tpl = character(), top = character()) {
  c(paste0("id: ", id), "kind: table", "label: Records by hierarchy",
    "codelists:", "  TRT01A:", "    - value: Drug X", "    - value: Control", top,
    "template:", "  name: tflspec_v1/t_hierarchy", "  population: SAF", "  from: ADAE", "  by: [TRT01A]",
    "  hierarchy: [AEBODSYS, AEDECOD]", tpl, "data:", "  - id: rec_sub", "    where: !r TRTEMFL == \"Y\"")
}

test_that("SR0752 t_hierarchy: the first row is there when any_row is true, under any_row_label", {
  d <- rbt_data_study(c("adsl", "adae"))
  # (the first row of the body: the row after the header's)
  first <- function(h) {
    r <- Filter(function(x) length(x) >= 3L, rbt_rows(h$rtf))
    r[[which(vapply(r, function(x) any(grepl("Drug X", x, fixed = TRUE)), NA))[1L] + 1L]][1L]
  }
  def <- rbt_run(d, "H-0752a", rbt_hier("H-0752a"))
  expect_identical(first(def), "Subjects with at least one event")
  lab <- rbt_run(d, "H-0752b", rbt_hier("H-0752b", c("  any_row: true", "  any_row_label: Any record")))
  expect_identical(first(lab), "Any record")
  off <- rbt_run(d, "H-0752c", rbt_hier("H-0752c", "  any_row: false"))
  expect_false(any(vapply(rbt_rows(off$rtf), function(r) any(grepl("at least one event", r, fixed = TRUE)), NA)))
  expect_true(grepl("DISORDERS", first(off)))
})

test_that("SR0758 SR1306 t_hierarchy: n (%) under the group's name and N; event_count adds Events after it; ref_group adds the pair's column", {
  d <- rbt_data_study(c("adsl", "adae"))
  head_of <- function(h) Filter(function(r) any(grepl("Drug X", r, fixed = TRUE)), rbt_rows(h$rtf))[[1L]]
  a <- rbt_run(d, "H-0758a", rbt_hier("H-0758a"))
  ha <- head_of(a)
  expect_true(any(grepl("n (%)", ha, fixed = TRUE)))
  expect_true(all(grepl("(N=", ha[grepl("Drug X|Control", ha)], fixed = TRUE)))
  expect_false(any(grepl("Events", unlist(rbt_rows(a$rtf)[1:3]), fixed = TRUE)))
  # event_count: after the n (%) of each group, an Events column; the cells in that order
  e <- rbt_run(d, "H-0758b", rbt_hier("H-0758b", "  event_count: true"))
  rows <- rbt_rows(e$rtf)
  sub <- Filter(function(r) any(grepl("n (%)", r, fixed = TRUE)), rows)[[1L]]
  expect_identical(sub[sub != ""], c("n (%)", "Events", "n (%)", "Events"))
  any_row <- rows[[which(vapply(rows, function(r) isTRUE(r[1L] == "Subjects with at least one event"), NA))[1L]]]
  expect_match(any_row[2L], "^79 [(]98[.]8[)]$")
  expect_identical(any_row[3L], "444")
  expect_match(any_row[4L], "^73 [(]93[.]6[)]$")
  expect_identical(any_row[5L], "326")
  # (the numbers as plain R counts them: subjects and records of the safety set's TEAEs)
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$USUBJID %in%
                        tflspec::adsl$USUBJID[tflspec::adsl$SAFFL %in% "Y"], ]
  expect_identical(c(nrow(ae[ae$TRT01A == "Drug X", ]), nrow(ae[ae$TRT01A == "Control", ])), c(444L, 326L))
  # a whole col_header of the report changes the heading
  ch <- c("col_header:", "  - {line: \"1\", cols: row_label}",
          "  - {line: \"1\", cols: .values, span: TRT01A, text: \"{col1}\\n(N={n1})\"}",
          "  - {line: \"2\", cols: row_label, text: \"\"}",
          "  - {line: \"2\", cols: .values, span: each, text: \"[{col}]\"}")
  c2 <- rbt_run(d, "H-0758c", rbt_hier("H-0758c", c("  event_count: true", paste0("  ", ch))))
  sub2 <- Filter(function(r) any(grepl("[Events]", r, fixed = TRUE)), rbt_rows(c2$rtf))
  expect_gte(length(sub2), 1L)
  # ref_group: the pair's difference column follows the groups'
  r <- rbt_run(d, "H-0758d", rbt_hier("H-0758d", c("  ref_group: Control", "  compare: [Drug X]")))
  hr <- head_of(r)
  expect_true(grepl("Drug X vs Control", hr[length(hr)], fixed = TRUE))
})

test_that("SR1308 t_hierarchy: sort_by levels takes the code list's order, a variable with no code list its letters'", {
  d <- rbt_data_study(c("adsl", "adae"))
  soc <- sort(unique(tflspec::adae$AEBODSYS[tflspec::adae$TRTEMFL %in% "Y"]), decreasing = TRUE)
  cl <- c("  AEBODSYS:", paste0("    - value: ", soc))
  h <- rbt_run(d, "H-1308", rbt_hier("H-1308", "  sort_by: levels", cl))
  first <- vapply(Filter(function(r) length(r) >= 3L, rbt_rows(h$rtf)), function(r) r[1L], "")
  # (the SOC rows, in the order the code list gives: the reverse of the letters')
  expect_identical(first[first %in% soc], soc)
  # (the terms under a SOC: no code list, the letters' order)
  ix <- match(soc, first)
  n_pt <- 0L
  for (k in seq_len(length(soc) - 1L)) {
    pt <- first[(ix[k] + 1L):(ix[k + 1L] - 1L)]
    pt <- pt[nzchar(pt)]
    expect_identical(pt, sort(pt))
    n_pt <- max(n_pt, length(pt))
  }
  expect_gt(n_pt, 1L)
})

test_that("SR0946 t_event extends page_standard and style_table: the page of the first, the table's look of the second", {
  t <- tflspec:::.series_read_yaml(file.path(rbt_dir(), "templates", "t_event.yml"))
  expect_identical(unlist(t$extends), c("page_standard", "style_table"))
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "label: A table", "template:", "  name: tflspec_v1/t_event", "  from: ADAE", "  by: [TRT01A]",
               "  events:", "    - {id: ANY, label: Any TEAE}"), f)
  o <- tfl_template_resolve(tflspec:::.series_read_yaml(f), study = list(settings = list()))
  p <- tfl_template_resolve(tflspec:::.series_read_yaml({
    g <- withr::local_tempfile(fileext = ".yml")
    writeLines(c("id: T-2", "kind: table", "label: A table", "template:", "  name: tflspec_v1/page_standard"), g)
    g
  }), study = list(settings = list()))
  expect_identical(o$page$rtf_page, p$page$rtf_page)
  s <- tflspec:::.series_read_yaml(file.path(rbt_dir(), "templates", "style_table.yml"))
  ids <- vapply(s$content, `[[`, "", "id")
  cards <- vapply(o$content, function(it) tflspec:::.schema_fn_name(it$fn), "")
  expect_true(all(c("plan_stub", "plan_blanks", "plan_columns") %in% cards))
})
