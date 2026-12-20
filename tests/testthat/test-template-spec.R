# A report written as a template SPEC (`template: {name, args}` in its YAML
# file): read and written, resolved between the study's layers and the
# report's own items, written out as its items (B), and its program the
# template's call with the study's lines after it (A).

ts_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))

ts_output <- function(content = list(tfl_item("plan_paginate_rows", list(max_rows = 24L))),
                      args = list()) {
  tfl_set_report_set(tfl_output("T-9", "table",
             codelists = list(TRT01A = list(list(value = "Drug X"), list(value = "Control"))),
             content = content,
             template = list(name = "demog", args = utils::modifyList(list(
               by = "TRT01A", continuous = "AGE", categorical = c("AGEGR1", "SEX"),
               labels = c(AGE = "Age (years)", AGEGR1 = "Age group, n (%)", SEX = "Sex, n (%)")),
               args))), "SAF")
}

test_that("a template SPEC is read and written back: the template's name and arguments, named vectors as maps", {
  o <- ts_output()
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  txt <- readLines(f)
  expect_true(any(grepl("^template:", txt)))
  # (its arguments directly under `template:`, beside `name:`)
  expect_true(any(grepl("^    AGE: Age \\(years\\)", txt)))
  expect_false(any(grepl("^  args:", txt)))
  back <- tfl_read_output(f)
  expect_identical(back$template$name, "demog")
  expect_identical(back$template$args$labels$SEX, "Sex, n (%)")
  expect_identical(back$template$args$categorical, c("AGEGR1", "SEX"))
  expect_output(print(back), "template: demog")
  # a figure designer's `template: km_simple` (a bare name) is an old form (P11)
  e <- tryCatch(tfl_output("F-1", "figure", template = "km_simple"), error = function(e) e)
  expect_s3_class(e, "tflspec_old_form")
  expect_identical(e$form, "template_preset")
  expect_s3_class(tfl_item("plan_cells", list(), from = "template:demog"), "tfl_item")
})

test_that("resolved: the template's items between the study's layers and the report's own; its analysis: under the report's", {
  s <- ts_study()
  ro <- tfl_resolve_output(ts_output(), s)
  from <- vapply(ro$content, `[[`, "", "from")
  fns <- vapply(ro$content, `[[`, "", "fn")
  expect_true("template:demog" %in% from)
  # the report's own item updates the template's argument by argument
  pr <- ro$content[[match("plan_paginate_rows", fns)]]
  expect_identical(pr$from, "own")
  expect_identical(pr$args, list(max_rows = 24L, split = "group_safe"))
  # a named-dots verb: the template's key and the study's beside it
  pc <- ro$content[[match("plan_cells", fns)]]
  expect_true(all(c("continuous", "categorical") %in% names(pc$args)))
  expect_identical(vapply(ro$ard$analyses, `[[`, "", "id"), c("BIGN", "CONT", "CAT"))
  expect_identical(ro$data$source, "ard")
  # the report's own analysis: entry replaces the template's of the same id
  own_ard <- list(analyses = list(list(id = "CAT", method = "categorical", data = "adsl_sub",
                                       by = "TRT01A", variables = "SEX")))
  o2 <- ts_output(); o2$ard <- own_ard
  ro2 <- tfl_resolve_output(o2, s)
  expect_identical(ro2$ard$analyses[[3L]]$variables, "SEX")
  # provenance: by argument, the template's marked (categorical's cell: the
  # study standard's, through the template's count_cell)
  rp <- tfl_resolve_output(ts_output(), s, provenance = TRUE)
  pc <- rp$content[[match("plan_cells", vapply(rp$content, `[[`, "", "fn"))]]
  expect_identical(unname(pc$arg_from[c("continuous", "categorical")]), c("template:demog", "template:demog"))
})

test_that("a study's default for a parameter that says where it is: taken, and a SPEC's other value says so", {
  # (the study's default cards: its copied series' style_table, plan 23 P4)
  d <- withr::local_tempdir()
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  f <- file.path(.study_series_root(d), "tflspec_v1", "templates", "style_table.yml")
  l <- readLines(f)
  l <- sub('na: "-"}', 'na: "-", continuous: {n: "{N:.0f}", Median: "{median:.1f}"}}', l, fixed = TRUE)
  writeLines(l, f)
  s <- tfl_read_study_spec(d)
  rows <- list(n = "{N:.0f}", Median = "{median:.1f}")
  ro <- tfl_resolve_output(ts_output(), s)
  expect_true("cells" %in% attr(ro, "template")$study)
  expect_identical(attr(ro, "template")$args$cells, rows)
  expect_match(paste(tfl_content_code(ro), collapse = "\n"), "study defaults: [a-z_, ]*cells")
  expect_message(tfl_resolve_output(ts_output(args = list(cells = list(n = "{N}"))), s),
                 "overrides the study standard")
})

test_that("what the call cannot say is written as the items; a wrong template is said", {
  s <- ts_study()
  # the report's own table roles
  o <- ts_output(content = list(tfl_item("table_plan", list(cols = "TRT01A", rows = list(grp = "variable")))))
  ro <- tfl_resolve_output(o, s)
  expect_false(attr(ro, "template")$ok)
  expect_message(code <- tfl_content_code(ro), "its items are written")
  expect_match(code, "table_plan(", fixed = TRUE, all = FALSE)
  bad <- ts_output(); bad$template$name <- "no_such"
  expect_error(tfl_resolve_output(bad, s), "no template")
  lst <- tfl_output("L-1", "table", template = list(name = "listing", args = list(data = "ADAE",
    columns = list(list(vars = "USUBJID", label = "Subject")))))
  expect_error(tfl_resolve_output(lst, s), "makes a listing")
})

test_that("templates = \"expand\": the sheets (and the study's ARD program) take a template report's analyses", {
  s <- ts_study()
  sh <- suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = ts_output()), templates = "expand"))
  a <- sh$ard$analyses
  expect_identical(a$analysis_id[a$output_id %in% "T-9"], c("BIGN", "CONT", "CAT"))
  expect_equal(nrow(sh$templates), 0L)
})

# a report's own column header over a template's keeps the template's stub heading (#635)
hs_form <- list(ae_soc_pt = ae_soc_args, ae_ser_soc_pt = ae_ser_args, ae_disc_soc_pt = ae_disc_args)
hs_output <- function(header = NULL, template = "ae_soc_pt") {
  tfl_set_report_set(tfl_output("T-9", "table",
             content = if (!is.null(header)) list(tfl_item("plan_col_header", list(header = header))) else
               list(tfl_item("plan_paginate_rows", list(max_rows = 24L))),
             template = list(name = if (template %in% names(hs_form)) "hierarchical" else template,
                             args = if (template == "demog") list(by = "TRT01A", continuous = "AGE", col_header = tfl_unset()) else if (template %in% names(hs_form)) hs_form[[template]](population = "SAF") else list(population = "SAF"))), "SAF")
}
hs_header <- function(o, s = ts_study()) {
  ro <- tfl_resolve_output(o, s)
  hit <- Filter(function(it) it$fn == "plan_col_header", ro$content)
  stopifnot(length(hit) == 1L)
  hit[[1L]]$args$header
}
hs_n <- list(list(line = "1", cols = ".values", span = "each", text = "{col}\n(N={n})"))
hs_cell <- function(h, line, col) Filter(function(c) c$line == line && identical(c$cols, col), h)

test_that("a report's N header without a stub cell keeps the template's stub heading, and a line for the .values", {
  for (tp in c("ae_soc_pt", "ae_ser_soc_pt", "ae_disc_soc_pt")) {
    h <- hs_header(hs_output(hs_n, tp))
    st <- hs_cell(h, "2", "row_label")
    expect_length(st, 1L)
    expect_match(st[[1L]]$text, "System Organ Class", fixed = TRUE)
    # the report's own N cell, and the empty line-2 .values cell that lines the header up
    expect_identical(hs_cell(h, "1", ".values")[[1L]]$text, "{col}\n(N={n})")
    expect_length(hs_cell(h, "2", ".values"), 1L)
    expect_null(hs_cell(h, "2", ".values")[[1L]]$text)
    expect_length(h, 4L)
  }
  # the program keeps it too
  ro <- tfl_resolve_output(hs_output(hs_n), ts_study())
  expect_match(paste(tfl_content_code(ro), collapse = "\n"), "System Organ Class", fixed = TRUE)
})

test_that("a report with its own stub cell, empty or not, replaces the template's header", {
  own <- c(list(list(line = "1", cols = "row_label", text = "Own heading")), hs_n)
  h <- hs_header(hs_output(own))
  expect_length(h, 2L)
  expect_identical(h[[1L]]$text, "Own heading")
  empty <- c(list(list(line = "1", cols = "row_label")), hs_n)
  h <- hs_header(hs_output(empty))
  expect_length(h, 2L)
  expect_false(any(vapply(h, function(c) !is.null(c$text) && grepl("Organ", c$text), NA)))
})

test_that("a header-less report is not changed, and a template with no header of its own adds no stub", {
  h <- hs_header(hs_output(NULL))
  expect_length(h, 4L)
  expect_match(hs_cell(h, "2", "row_label")[[1L]]$text, "System Organ Class", fixed = TRUE)
  # demog with its header unset (none of its own): only the report's cell
  expect_no_condition(h <- hs_header(hs_output(hs_n, "demog")))
  expect_identical(h, hs_n)
})

test_that("a study layer's header below (the template has none) is not brought back as a stub", {
  # the study's defaults head the stub "Characteristic"; demog (header unset) makes none, so the
  # item below the report's is the study's, not the template's: only the report's cell
  o <- hs_output(hs_n, "demog")
  o$extends <- "defaults"
  expect_no_condition(h <- hs_header(o))
  expect_identical(h, hs_n)
})
