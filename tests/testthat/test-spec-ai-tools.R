# tflspec's AI helpers that tflplanner's kit calls (tflspec::.ai_*)

test_that("a design's preset written as a template is the design's preset, not a template SPEC", {
  expect_true(tflspec:::.fig_preset_named(list(name = "box_by_visit")))
  expect_false(tflspec:::.fig_preset_named(list(name = "km")))
  expect_false(tflspec:::.fig_preset_named(list(name = "no_such")))
  expect_false(tflspec:::.fig_preset_named("box_by_visit"))
  # a name of both (forest_hr): without the template SPEC's required
  # arguments the preset, with them the template SPEC
  expect_true(tflspec:::.fig_preset_named(list(name = "forest_hr")))
  expect_false(tflspec:::.fig_preset_named(list(name = "forest_hr", param = "OS")))
  expect_null(tflspec:::.tpl_spec_of(tfl_output("F-3", "figure", template = list(name = "forest_hr"))))
  o <- tfl_output("F-1", "figure", template = list(name = "box_by_visit"))
  expect_null(tflspec:::.tpl_spec_of(o))
  expect_identical(tflspec:::.fig_design_of_output(o)$template, "box_by_visit")
  expect_identical(tflspec:::.tpl_spec_of(tfl_output("F-2", "figure",
                                                      template = list(name = "km")))$name,
                   "km")
})

test_that("codelists written as plain values are read as {value, label} (E9)", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-1", "kind: figure", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "label: KM", "codelists:",
               "  TRT01P: [Placebo, Drug A]",
               "  SEX:", "    - {value: F, label: Female}"), f)
  o <- tfl_read_output(f)
  expect_identical(o$codelists$TRT01P[[2L]], list(value = "Drug A", label = "Drug A"))
  expect_identical(o$codelists$SEX[[1L]], list(value = "F", label = "Female"))
  rows <- tflspec:::.codelists_rows(o$codelists, "F-1")
  expect_identical(rows$label, c("Placebo", "Drug A", "Female"))
})

test_that("the review levels: a kind each, the default for a kind not said, none", {
  lv <- tflspec:::.ai_review_levels
  expect_identical(lv(list()), c(figure = 3L, table = 2L, listing = 1L))
  expect_identical(lv(list(table = 3)), c(figure = 3L, table = 3L, listing = 1L))
  expect_identical(lv(1), c(figure = 1L, table = 1L, listing = 1L))
  expect_identical(lv(list(listing = "none", figure = FALSE)), c(figure = NA, table = 2L, listing = NA))
  expect_error(lv(list(tables = 2)), "the kinds are figure, table, listing; not tables")
  expect_error(lv(list(figure = "high")), "figure is 0 to 3, or none; not high")
  # a list of values, or YAML's yes (TRUE), is no level
  expect_error(lv(c(1, 2)), "figure is one value, 0 to 3 or none; not a list (1, 2)", fixed = TRUE)
  expect_error(lv(list(table = c(0L, 3L))), "table is one value, 0 to 3 or none; not a list", fixed = TRUE)
  expect_error(lv(TRUE), "figure is 0 to 3, or none; not yes / true", fixed = TRUE)
  expect_error(lv(list(listing = TRUE)), "listing is 0 to 3, or none; not yes / true", fixed = TRUE)
  expect_identical(lv(list(listing = FALSE)), c(figure = 3L, table = 2L, listing = NA))
})

test_that("ai: ask_when was removed: it stops as an old form, `run` replaces it", {
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(d)
  write_study_yml(d, c("study_id: X", "ai:", "  ask_when: always", "  max_rounds: 2"))
  e <- tryCatch(tflspec:::.ai_spec_settings(d), error = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$problems$form, "ai_ask_when")
  expect_match(conditionMessage(e), "`ai: run` (one or batch) replaces it", fixed = TRUE)
  # no ask_when: read
  d2 <- file.path(withr::local_tempdir(), "study")
  dir.create(d2)
  write_study_yml(d2, c("study_id: X", "ai:", "  max_rounds: 2"))
  expect_no_message(s <- tflspec:::.ai_spec_settings(d2))
  expect_identical(s$max_rounds, 2L)
})

test_that("ai: connection and repair_rounds (the API route) are read; repair_rounds defaults to 2", {
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(d)
  write_study_yml(d, c("study_id: X", "ai:", "  connection: x", "  repair_rounds: 1"))
  s <- tflspec:::.ai_spec_settings(d)
  expect_identical(s$connection, "x")
  expect_identical(s$repair_rounds, 1L)
  d2 <- file.path(withr::local_tempdir(), "study")
  dir.create(d2)
  write_study_yml(d2, c("study_id: X", "ai:", "  max_rounds: 2"))
  s2 <- tflspec:::.ai_spec_settings(d2)
  expect_identical(s2$repair_rounds, 2L)
  expect_null(s2$connection)
})

test_that("a report number in a cell with a line break: its key", {
  expect_identical(.ai_id_key("Table 14.1.1\nDemographics"), "T14.1.1")
  expect_identical(.ai_id_type("Listing 16.2.1\n(all subjects)"), "listing")
})

test_that("the tool's own width assumption is in the study's language", {
  en <- tflspec:::.ai_widths_assumptions("T-1", "en")
  ja <- tflspec:::.ai_widths_assumptions("T-1", "ja")
  expect_match(en$assumption, "^Column widths: the default proportions")
  expect_true(grepl("\u5217\u5e45", ja$assumption))
  expect_false(grepl("Column widths", ja$assumption, fixed = TRUE))
  expect_true(grepl("\u5217\u5e45", ja$question))
  expect_identical(ja$value, en$value)
  expect_identical(ja$item, "widths")
  expect_true(tflspec:::.ai_is_ja("Japanese"))
  expect_false(tflspec:::.ai_is_ja(NULL))
})

test_that("the default rule: the user's three tiers, the row headings keeping their content", {
  w <- function(body, stub = 1L, ...) tflspec:::.tfl_default_widths(body, stub, ...)
  vals <- function(k) stats::setNames(as.list(rep("40 (51.3%)", k)), paste0("C", seq_len(k)))
  tab <- function(stub, k) as.data.frame(c(list(row_label = stub), vals(k)))
  age <- c("Age group, n (%)", "    65-80")
  # 1: each value 60 / (n + 1) % of the 120, the stub the rest -- 70:30,
  # 60:20:20, 55:15:15:15
  expect_identical(unname(as.vector(w(tab(age, 1)))), c(84L, 36L))
  expect_identical(unname(as.vector(w(tab(age, 2)))), c(72L, 24L, 24L))
  x <- w(tab(age, 3))
  expect_identical(unname(as.vector(x)), c(66L, 18L, 18L, 18L))
  expect_identical(attr(x, "tier"), 1L)
  expect_identical(names(x), c("row_label", "C1", "C2", "C3"))
  # 2: ten value columns of 12 leave nothing; of 8 (two lines) the stub its
  # content (18)
  y <- w(tab(age, 10))
  expect_identical(attr(y, "tier"), 2L)
  expect_true(all(y[-1L] == 8L))
  expect_identical(unname(y[1L]), 40L)
  # a long stub (28, kept up to 30) with twelve columns stays at 2: 24 is
  # less than it keeps, but two value columns or more
  long <- "a long row heading of text"
  t2 <- w(tab(long, 12))
  expect_identical(attr(t2, "tier"), 2L)
  expect_identical(unname(t2[1L]), 24L)
  # 3: with fourteen, 8 is left: all equal, the stub two
  z <- w(tab(long, 14))
  expect_identical(attr(z, "tier"), 3L)
  expect_identical(unname(z[1L]), 2L * unname(z[2L]))
  expect_true(all(z[-1L] == z[2L]))
})

test_that("a table that says its widths is left as it is", {
  o <- spec_output("table", "T-1", content = list(
    tfl_item("table_plan", list(cols = "TRT01A")),
    tfl_item("plan_columns", list(widths = list(row_label = 5, .values = 2)))))
  expect_true(.ai_has_widths(o))
  expect_null(.ai_table_widths(o, o, NULL))
})

test_that("a listing's columns get widths from their variables and headers", {
  vars <- data.frame(dataset = "ADAE", variable = c("USUBJID", "ASTDT", "ASTDY", "AEDECOD"),
                     kind = c("char", "date", "num", "char"), stringsAsFactors = FALSE)
  col <- function(v, label, width = NULL) {
    tfl_call("listing_col", c(list(vars = as.list(v), label = label), if (!is.null(width)) list(width = width)))
  }
  o <- spec_output("listing", "L-1", content = list(tfl_item("plan_listing", list(cols = list(
    col("USUBJID", "Subject"), col("ASTDT", "Start date"), col("ASTDY", "Study day of onset"),
    col(c("AEBODSYS", "AEDECOD"), "SOC / PT"), col("ASTDY", "Day", width = 6))))))
  o$data <- list(source = "dataset", data = "adae_sub")
  o$ard <- list(analysis_data = list(list(id = "adae_sub", from = "ADAE")))
  w <- vapply(.ai_listing_widths(o, vars)$content[[1L]]$args$cols, function(cl) cl$args$width, 1)
  expect_identical(unname(w), c(12, 10, 18, 20, 6))
  # a table is not touched
  t1 <- spec_output("table", "T-1", content = list(tfl_item("table_plan", list(cols = "TRT01A"))))
  expect_identical(.ai_listing_widths(t1, vars), t1)
})

test_that("a style's widths are the fallback: a template's own widths go over them", {
  pc <- function(from, tpl = NULL) {
    o <- list(content = list(tfl_item("plan_columns",
      list(widths = list(row_label = 40, .values = 18)), from = from)))
    if (!is.null(tpl)) attr(o, "template") <- tpl
    o
  }
  auto <- list(name = "stf_t02_demog", args = list())
  expect_identical(tflspec:::.tpl_get("stf_t02_demog", "test")$params$widths$default, "auto")
  # (a template that says its widths, "auto": the style's do not count)
  expect_false(tflspec:::.ai_has_widths(pc("defaults", auto)))
  expect_false(tflspec:::.ai_has_widths(pc("style:small_table", auto)))
  # (no template, one with no widths param (pk_conc), or widths NULL: the
  # style's are the report's)
  expect_true(tflspec:::.ai_has_widths(pc("defaults", list(name = "pk_conc", args = list()))))
  expect_true(tflspec:::.ai_has_widths(pc("defaults")))
  expect_true(tflspec:::.ai_has_widths(pc("defaults", list(name = "stf_t02_demog", args = list(widths = NULL)))))
  # (the template's or the report's own item always counts)
  expect_true(tflspec:::.ai_has_widths(pc("template:stf_t02_demog", auto)))
  expect_true(tflspec:::.ai_has_widths(pc("own", auto)))
})

test_that("widths auto replaces the style's fixed widths in place, its other arguments kept", {
  o <- list(kind = "table", codelists = list(), content = list(
    tfl_item("table_plan", list(cols = "TRT01A")),
    tfl_item("plan_columns", list(decimal = ".values", widths = list(row_label = 40, .values = 18)),
             from = "defaults"),
    tfl_item("plan_paginate_rows", list(n = 20))))
  attr(o, "template") <- list(name = "stf_t02_demog", args = list(by = "TRT01A", total = FALSE))
  ard <- data.frame(group1 = "TRT01A", group1_level = I(list("A", "B")), stringsAsFactors = FALSE)
  out <- tflspec:::.tpl_auto_widths(o, ard)
  fns <- vapply(out, `[[`, "", "fn")
  expect_identical(sum(fns == "plan_columns"), 1L)
  pc <- out[[which(fns == "plan_columns")]]
  expect_equal(pc$args$widths, c(35, 65 / 2, 65 / 2))
  expect_identical(pc$args$decimal, ".values")
  expect_identical(pc$from, "template:stf_t02_demog")
  # (no template's say: the style's widths stay)
  attr(o, "template")$args$widths <- NULL
  attr(o, "template")$args <- c(attr(o, "template")$args, list(widths = NULL))
  expect_identical(tflspec:::.tpl_auto_widths(o, ard), o$content)
})

test_that("spec/_assumptions.yml that is empty or a scalar is no assumptions", {
  d <- withr_tempdir()
  dir.create(file.path(d, "spec"))
  f <- file.path(d, "spec", "_assumptions.yml")
  writeLines("", f)
  expect_identical(nrow(tflspec:::.ai_folder_assumptions(d)), 0L)
  writeLines("just a sentence", f)
  expect_identical(nrow(tflspec:::.ai_folder_assumptions(d)), 0L)
})

test_that("spec/_assumptions.yml under an `assumptions:` key, a bare sentence an item", {
  d <- withr_tempdir()
  dir.create(file.path(d, "spec"))
  writeLines(c("assumptions:", "  - No imputation of missing ages",
               "  - {output_id: T-1, where: analyses, item: A1, assumption: Age in years}"),
             file.path(d, "spec", "_assumptions.yml"))
  a <- tflspec:::.ai_folder_assumptions(d)
  expect_identical(a$assumption, c("No imputation of missing ages", "Age in years"))
  expect_identical(a$output_id, c(NA, "T-1"))
})

test_that(".ai_half_width() keeps an NA among full-width numbers", {
  expect_identical(.ai_half_width(c("\uff14.1.1", NA)), c("4.1.1", NA))
})

# spec: SR0062 (1-7-1-1, a listing's cards), SR0756 (3-10-8, a listing's empty_text as plan_empty)
test_that("a listing template's content is among the AI listing functions, with by too", {
  fns <- function(...) {
    r <- tfl_template_resolve(list(id = "X", kind = "listing", template = list(
      name = "tflspec_v1/l_records", from = "ADAE", columns = list(list(vars = "USUBJID")), ...)))
    vapply(r$content, function(i) i$fn, "")
  }
  plain <- fns()
  page <- fns(by = "TRT01A", by_break = "page")
  block <- fns(by = "TRT01A", by_break = "block")
  expect_true("plan_empty" %in% plain)
  expect_true(all(c("plan_hide", "plan_row_group") %in% c(page, block)))
  expect_true(all(c(plain, page, block) %in% tflspec:::.ai_listing_functions))
})
