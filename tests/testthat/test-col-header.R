# The column header written in one argument, col_header (SR1399 to SR1404):
# one basic test for each row, with an ordinary report.

ch_report <- function(tpl = "t_summary", ...) {
  args <- list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX")
  if (tpl != "t_summary") args <- list(by = "TRT01A")
  list(id = "X", kind = "table",
       template = c(list(name = paste0("tflspec_v1/", tpl)), utils::modifyList(args, list(...))))
}
ch_study <- list(settings = list())

# the header cells the resolved report hands to plan_col_header
ch_card <- function(report) {
  o <- tfl_template_resolve(report, study = ch_study)
  for (it in unclass(o)[["content"]]) {
    if (identical(unclass(it)[["fn"]], "plan_col_header")) return(unclass(it)[["args"]][["header"]])
  }
}

test_that("SR1399: the whole column header is one argument, cells with line, cols, span, text", {
  r <- ch_report()
  r$template$col_header <- list(
    list(line = "1", cols = "row_label", text = "Arm"),
    list(line = "1", cols = ".values", span = "each", text = "{col}\n(N={n})"))
  cells <- tflspec:::.ch_frame(ch_card(r))
  expect_identical(cells$text, c("Arm", "{col}\n(N={n})"))
  # the row-label column is a column like the others: a cell may sit on it with text
  expect_identical(cells$cols, c("row_label", ".values"))
})

test_that("SR1400: absent and ~ give the header the table's own arguments make", {
  r <- ch_report(by = c("TRT01A", "SEX"), total = TRUE)
  a <- tfl_col_header_auto(r, study = ch_study)
  expect_identical(a$line, c("1", "1", "2", "2", "2"))
  expect_true("TRT01A" %in% a$span)
  expect_identical(attr(a, "keys"), c("TRT01A", "SEX"))
  r0 <- r; r0$template["col_header"] <- list(NULL)
  expect_equal(tflspec:::.ch_frame(ch_card(r0)), tflspec:::.ch_frame(a), ignore_attr = TRUE)
  # one by: the arm names over Characteristic and (N={n})
  a1 <- tfl_col_header_auto(ch_report(), study = ch_study)
  expect_identical(a1$text, c(NA, "{col}", "Characteristic", "(N={n})"))
})

test_that("SR1401: a header equal to the automatic one is unedited; a changed one is kept and fitted", {
  r <- ch_report()
  expect_true(tfl_col_header_unedited(r, study = ch_study))
  r$template$col_header <- tflspec:::.ch_cells(tfl_col_header_auto(r, study = ch_study))
  expect_true(tfl_col_header_unedited(r, study = ch_study))
  # (a cell with no text, written as `text: ''`)
  r$template$col_header[[1L]]$text <- ""
  expect_true(tfl_col_header_unedited(r, study = ch_study))
  r$template$col_header[[3L]]$text <- "Variable"
  expect_false(tfl_col_header_unedited(r, study = ch_study))
  # a second by: the edited text stays, the first by gets its line
  r$template$by <- c("TRT01A", "SEX")
  f <- tfl_col_header_fit(r, study = ch_study)
  expect_true("Variable" %in% f$header$text)
  expect_identical(f$added, "TRT01A")
  expect_identical(nrow(f$header), 6L)
  expect_identical(attr(f$header, "lines")$variable[1:2], c("TRT01A", "SEX"))
})

test_that("SR1402: an edited header with no line for a column variable stops, naming it and ~", {
  r <- ch_report()
  r$template$col_header <- tflspec:::.ch_cells(tfl_col_header_auto(r, study = ch_study))
  r$template$by <- c("TRT01A", "SEX")
  # (the second by's value line is there ({col} is the last key); the first by has none)
  expect_error(tfl_template_resolve(r, study = ch_study), "no line for TRT01A")
  expect_error(tfl_template_resolve(r, study = ch_study), "~")
  # more lines than needed is no error
  r2 <- ch_report()
  r2$template$col_header <- c(tflspec:::.ch_cells(tfl_col_header_auto(r2, study = ch_study)),
                              list(list(line = "3", cols = "row_label", text = "extra")))
  expect_no_error(tfl_template_resolve(r2, study = ch_study))
})

test_that("SR1403: a cell may carry align, bold, border_top and border_bottom", {
  r <- ch_report()
  r$template$col_header <- list(
    list(line = "1", cols = "row_label", text = "Arm", bold = TRUE, border_bottom = TRUE),
    list(line = "1", cols = ".values", span = "each", text = "{col}", align = "center"))
  cells <- tflspec:::.ch_frame(ch_card(r))
  expect_identical(cells$bold, c("true", NA))
  expect_identical(cells$align, c(NA, "center"))
})

test_that("SR1404: t_event, t_listing_summary and t_pk_conc have col_header, the row-label column is row_label", {
  for (tpl in c("t_event", "t_listing_summary", "t_pk_conc")) {
    expect_true("col_header" %in% tfl_arg_defs(template = paste0("tflspec_v1/", tpl))$name, info = tpl)
  }
  a <- tfl_col_header_auto(list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/t_event", from = "ADAE", by = "TRT01A",
    events = list(list(id = "ANY", label = "Any event")))), study = ch_study)
  expect_true("row_label" %in% a$cols)
  expect_false("group" %in% a$cols)
})

test_that("SR1400: a study spec (tfl_read_study_spec) is a study for the three functions", {
  skip_on_cran()
  skip_if_not_installed("haven")
  st <- tfl_read_study_spec(tsr_study(tempfile("chs")))
  r <- ch_report()
  a <- tfl_col_header_auto(r, study = st)
  expect_equal(a, tfl_col_header_auto(r, study = ch_study), ignore_attr = TRUE)
  expect_true(tfl_col_header_unedited(r, study = st))
  expect_true(is.list(tfl_col_header_fit(r, study = st)))
})

test_that("SR1402: the line rule is reachable from tflplanner (.ch_frame, .ch_lines)", {
  fr <- tflspec::.ch_frame(list(list(line = "1", cols = ".values", span = "TRT01A", text = "{col1}"),
                                list(line = "2", cols = ".values", span = "SEX", text = "{col}")))
  expect_identical(names(fr), c("line", "cols", "span", "text", "align", "bold", "border_top", "border_bottom"))
  ln <- tflspec::.ch_lines(fr, c("TRT01A", "SEX"))
  expect_identical(ln$variable, c("TRT01A", "SEX"))
})

test_that("SR1400, SR1402, SR1407: a child template's default header is used when it fits, the automatic one when it does not; the report's own wrong header stops", {
  st <- withr::local_tempdir("chc")
  writeLines(c("spec_version: 3", "study_id: STUDY-CH"), file.path(st, "study.yml"))
  copy_series_templates(st, "tflspec_v1/t_shift")
  f <- list.files(st, "^t_shift[.]yml$", recursive = TRUE, full.names = TRUE)
  writeLines(c("name: one", "extends: t_shift", "params:", "  col_header:", "    default:",
               "      - {line: '1', cols: row_label, text: Own}",
               "      - {line: '1', cols: .values, span: TRT01A, text: \"{col1}\"}",
               "      - {line: '2', cols: .values, span: each, text: \"{col}\"}"),
             file.path(dirname(f), "one.yml"))
  sp <- tfl_read_study_spec(st)
  rep <- function(by = "TRT01A", ...) tfl_output("T-1", "table", study = st, template = list(
    name = "tflspec_v1/one", population = "SAF", by = by, ...))
  txt <- function(r) {
    o <- tfl_template_resolve(r, study = st)
    for (it in unclass(o)[["content"]]) {
      h <- unclass(it)[["args"]][["header"]]
      if (!is.null(h) && identical(unclass(it)[["fn"]], "plan_col_header")) return(unlist(h))
    }
  }
  # one by variable: the default is used (absent, and the functions)
  expect_true("Own" %in% txt(rep()))
  expect_true("Own" %in% tfl_col_header_auto(rep(), study = st)$text)
  expect_true(tfl_col_header_unedited(rep(), study = st))
  # two: the default has no line for SEX, so the automatic header, no stop, a note
  two <- rep(c("TRT01A", "SEX"))
  expect_false("Own" %in% txt(two))
  expect_false("Own" %in% tfl_col_header_auto(two, study = st)$text)
  expect_true(tfl_col_header_unedited(two, study = st))
  def <- .tpl_def("tflspec_v1/one", st)
  nt <- .tpl_header_note_rows(def, two, sp, "T-1", "tflspec_v1/one")
  expect_identical(nt$level, "note")
  expect_match(nt$message, "no line for SEX", fixed = TRUE)
  expect_equal(nrow(.tpl_header_note_rows(def, rep(), sp, "T-1", "tflspec_v1/one")), 0L)
  # the report's own header that lacks a line stops, and says where ~ goes back to
  own <- list(list(line = "1", cols = ".values", text = "x"))
  expect_error(tfl_template_resolve(rep(col_header = own), study = st), "the template's header")
  expect_error(tfl_template_resolve(rep(c("TRT01A", "SEX"), col_header = own), study = st), "the automatic header")
})

test_that("SR1401: tfl_col_header_fit(was =) takes the line of a variable that went: the round trip gives the header back", {
  v1 <- list(list(line = "1", cols = "row_label", text = "Variable"),
             list(line = "1", cols = ".values", span = "each", text = "{col}"),
             list(line = "2", cols = ".values", span = "each", text = "(N={n})"))
  v2 <- list(list(line = "1", cols = ".values", span = "each", text = "{col}"),
             list(line = "2", cols = "row_label", text = "Variable"),
             list(line = "2", cols = ".values", span = "each", text = "(N={n})"))
  rep1 <- function(tpl, by, hdr, total) {
    args <- if (tpl == "t_summary") list(by = by, categorical = "RACE", total = total, col_header = hdr)
            else list(from = "ADAE", by = by, hierarchy = c("AEBODSYS", "AEDECOD"), total = total, col_header = hdr)
    list(id = "X", kind = "table", template = c(list(name = paste0("tflspec_v1/", tpl), population = "SAF"), args))
  }
  strip <- function(f) { f <- as.data.frame(f); attr(f, "lines") <- NULL; attr(f, "keys") <- NULL; f }
  fit <- function(tpl, by, hdr, total, was_by, was_hdr = hdr) {
    tfl_col_header_fit(rep1(tpl, by, tflspec:::.ch_cells(hdr), total), study = ch_study,
                       was = rep1(tpl, was_by, tflspec:::.ch_cells(was_hdr), total))
  }
  for (tpl in c("t_summary", "t_hierarchy")) for (total in c(FALSE, TRUE)) for (v in list(v1, v2)) {
    info <- paste(tpl, total, v[[1L]]$cols)
    step1 <- strip(tflspec:::.ch_frame(v))
    # step 2: a by added; the fit adds the automatic line of TRT01A
    h2 <- tfl_col_header_fit(rep1(tpl, c("TRT01A", "SEX"), v, total), study = ch_study,
                             was = rep1(tpl, "TRT01A", v, total))
    expect_identical(h2$added, "TRT01A", info = info)
    # step 3: the by taken away again: the added line goes, the header of step 1 is back
    h3 <- fit(tpl, "TRT01A", h2$header, total, c("TRT01A", "SEX"))
    expect_true("SEX" %in% h3$removed, info = info)
    expect_identical(strip(h3$header), step1, info = info)
  }
  # without `was`: nothing is taken out (two lines name the variable now)
  h2 <- tfl_col_header_fit(rep1("t_summary", c("TRT01A", "SEX"), v1, FALSE), study = ch_study)
  h3b <- tfl_col_header_fit(rep1("t_summary", "TRT01A", tflspec:::.ch_cells(h2$header), FALSE), study = ch_study)
  expect_gt(nrow(h3b$header), 3L)
  # the user edited the added line: it stays, the line that was SEX's goes
  e <- h2$header
  e$text[e$line == "1" & e$cols == ".values"] <- "Arm {col1}"
  h4 <- fit("t_summary", "TRT01A", e, FALSE, c("TRT01A", "SEX"))
  expect_true("SEX" %in% h4$removed)
  expect_true("Arm {col1}" %in% h4$header$text)
  expect_false("{col}" %in% h4$header$text)
  expect_true("(N={n})" %in% h4$header$text)
})

test_that("SR1400: sample_dm_fn has its automatic header; a template with no col_header says so", {
  a <- tfl_col_header_auto(list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/sample_dm_fn", by = "TRT01A")), study = ch_study)
  expect_identical(a$text[!is.na(a$text)], "{col}")
  expect_error(tfl_col_header_auto(list(id = "X", kind = "listing", template = list(
    name = "tflspec_v1/l_records", from = "ADAE", columns = "AEDECOD")), study = ch_study), "has no `col_header`")
})

test_that("SR1402: for each shipped template with a col_header, the column variables it names are the table's columns", {
  for (tpl in c("t_summary", "t_dm_baseline", "t_hierarchy", "t_shift", "t_by_visit", "t_event",
                "t_listing_summary", "t_pk_conc", "sample_dm_fn")) {
    if (is.null(ep_reports[[tpl]])) next
    f <- tempfile(fileext = ".yml")
    writeLines(c("id: X", ep_reports[[tpl]]), f)
    o <- tfl_template_resolve(.series_read_yaml(f), study = ch_study)
    plan <- Filter(function(it) identical(.schema_fn_name(unclass(it)[["fn"]]), "table_plan"), unclass(o)[["content"]])
    keys <- attr(o, "col_header")$keys
    if (!length(plan)) next
    expect_identical(as.character(unlist(unclass(plan[[1L]])[["args"]][["cols"]])), keys, info = tpl)
  }
})

test_that("SR1402: t_shift's own three-line header (arm; a text over the arm; the categories) fits its columns", {
  own <- list(list(line = "1", cols = "row_label"),
              list(line = "1", cols = ".values", span = "TRT01A", text = "{col1} (N={n})"),
              list(line = "2", cols = "row_label"),
              list(line = "2", cols = ".values", span = "TRT01A", text = "Worst Post-baseline [a]"),
              list(line = "3", cols = "row_label", text = "Baseline category"),
              list(line = "3", cols = ".values", span = "each", text = "{col}"))
  expect_no_error(tfl_template_resolve(ch_report("t_shift", col_header = own), study = ch_study))
  # no line for the categories: a misfit
  expect_error(tfl_template_resolve(ch_report("t_shift", col_header = own[1:4]), study = ch_study), "no line for")
})

test_that("SR1400: the automatic header is the header the table prints, a card's or a content function's", {
  for (tpl in c("t_summary", "t_hierarchy", "t_shift", "t_by_visit", "t_event",
                "t_listing_summary", "t_pk_conc", "sample_dm_fn")) {
    if (is.null(ep_reports[[tpl]])) next
    f <- tempfile(fileext = ".yml")
    writeLines(c("id: X", ep_reports[[tpl]]), f)
    rep <- .series_read_yaml(f)
    o <- tfl_template_resolve(rep, study = ch_study)
    if (is.null(attr(o, "col_header"))) next
    used <- NULL
    for (it in unclass(o)[["content"]]) {
      a <- unclass(it)[["args"]]
      used <- a[["header"]] %||% a[["col_header"]] %||% used
    }
    expect_equal(tflspec:::.ch_frame(tfl_col_header_auto(rep, study = ch_study)),
                 tflspec:::.ch_frame(used), ignore_attr = TRUE, info = tpl)
  }
})

test_that("SR0217: col_header: !unset takes the header away (no header card), for each template with a col_header", {
  for (tpl in c("t_summary", "t_hierarchy", "t_shift", "t_by_visit", "t_event",
                "t_listing_summary", "t_pk_conc", "sample_dm_fn")) {
    if (is.null(ep_reports[[tpl]])) next
    f <- tempfile(fileext = ".yml")
    writeLines(c("id: X", ep_reports[[tpl]]), f)
    rep <- .series_read_yaml(f)
    rep$template[["col_header"]] <- tfl_unset()
    o <- tfl_template_resolve(rep, study = ch_study)
    fns <- vapply(unclass(o)[["content"]], function(it) unclass(it)[["fn"]], "")
    if (tpl == "sample_dm_fn") {
      sd <- Filter(function(it) identical(unclass(it)[["fn"]], "sample_dm_table"), unclass(o)[["content"]])
      expect_null(unclass(sd[[1L]])[["args"]][["col_header"]], info = tpl)
    } else {
      expect_false("plan_col_header" %in% fns, info = tpl)
    }
    if (!is.null(attr(o, "col_header"))) {
      expect_false(tfl_col_header_unedited(rep, study = ch_study), info = tpl)
      expect_identical(nrow(tfl_col_header_fit(rep, study = ch_study)$header), 0L, info = tpl)
    }
  }
})
