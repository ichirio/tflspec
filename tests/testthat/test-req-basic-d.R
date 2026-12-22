# Basic normal-path tests of chapter 1 requirements (functional spec,
# tfl_dev spec/tflspec/01-template-spec.md), named by their IDs.  One check
# of each requirement only; the edges and errors come after the spec settles.
# Fictional data only.

# A study of the sample ADSL and ADAE, its series copied, and one report
# SPEC `lines` (spec/outputs/T-R.yml); gives the ARD program's lines
rbd_ard_code <- function(lines, env = parent.frame()) {
  skip_if_not_installed("haven")
  d <- withr_tempdir(env)
  dir.create(file.path(d, "adam"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adae), file.path(d, "adam", "adae.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "RB-1"))
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("id: T-R", "kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}", lines),
             file.path(d, "spec", "outputs", "T-R.yml"))
  tfl_ard_code(tfl_read_study_spec(d), "T-R", save = FALSE)
}

rbd_data <- c(
  "data:",
  "  - id: adsl_sub", "    from: ADSL", "    population: SAF",
  "  - id: adae_sub", "    from: ADAE", "    subjects_in: adsl_sub",
  "    where: !r AESER == \"Y\"",
  "    then: !r dplyr::distinct(USUBJID, .keep_all = TRUE)",
  "  - id: adsl_old", "    from: ADSL", "    code: !r dplyr::filter(ADSL, AGE >= 65)")

# a series `name` under `root` with one template `tpl` whose plan_labels
# card labels SEX `label`
rbd_series <- function(root, name, tpl, label) {
  d <- file.path(root, name)
  dir.create(file.path(d, "templates"), recursive = TRUE)
  sy <- readLines(system.file("series", "tflspec_v1", "series.yml", package = "tflspec"), warn = FALSE)
  writeLines(sub("^name: tflspec_v1$", paste0("name: ", name), sy), file.path(d, "series.yml"))
  # (the styles its template extends)
  file.copy(list.files(file.path(tfl_series_dir("tflspec_v1"), "templates"), "^(page|style)_.*[.]yml$",
                       full.names = TRUE), file.path(d, "templates"))
  writeLines(c(paste0("name: ", tpl), "label: A table", "extends: [page_standard, style_table]",
               "data:", "  - id: adsl_sub", "    from: ADSL",
               "analysis:", "  - id: CAT", "    method: categorical", "    data: adsl_sub",
               "    by: [TRT01A]", "    variables: [SEX]",
               "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
               paste0("  - plan_labels: {SEX: ", label, "}")),
             file.path(d, "templates", paste0(tpl, ".yml")))
  invisible(d)
}

rbd_report <- function(template) {
  f <- tempfile(fileext = ".yml")
  writeLines(c("id: T-S", "kind: table", "label: x", "template:", paste0("  name: ", template)), f)
  on.exit(unlink(f))
  tflspec:::.series_read_yaml(f)
}

rbd_sex_label <- function(o) {
  fn <- vapply(o$content, function(it) it$fn, "")
  a <- o$content[fn == "plan_labels"][[1L]]$args
  a$SEX %||% a$variable$SEX
}

test_that("SR0274 two series hold a template of the same name, each named series/template", {
  root <- withr::local_tempdir()
  rbd_series(root, "rb_one", "same", "One")
  rbd_series(root, "rb_two", "same", "Two")
  withr::local_options(tflspec.series_dir = root)
  st <- list(settings = list(output_path = "output/tfl"))
  expect_identical(rbd_sex_label(tfl_template_resolve(rbd_report("rb_one/same"), study = st)), "One")
  expect_identical(rbd_sex_label(tfl_template_resolve(rbd_report("rb_two/same"), study = st)), "Two")
})

test_that("SR0281 series.yml takes the keys of the table", {
  root <- withr::local_tempdir()
  d <- file.path(root, "rb_keys")
  dir.create(file.path(d, "templates"), recursive = TRUE)
  # (template_names: is not implemented yet, 1-2-4)
  writeLines(c("name: rb_keys", "label: Keys", "released: 2026-12-09", "fixes: []",
               "needs: tflspec (>= 0.0)", "values:", "  total: true",
               "descriptions:", "  total: The Total column.",
               "codelists:", "  SEX: [{value: F, label: Female}]",
               "groups:", "  - {id: look, label: Look}"),
             file.path(d, "series.yml"))
  s <- tfl_series_read("rb_keys", dir = root)
  expect_s3_class(s, "tfl_series")
  expect_identical(s$name, "rb_keys")
  expect_identical(s$label, "Keys")
  expect_identical(s$values, list(total = TRUE))
  expect_identical(s$descriptions, c(total = "The Total column."))
  expect_identical(s$fixes, list())
})

test_that("SR0499 SR0502 SR0862 a data row's where: !r, then: !r and code: !r reach the program", {
  code <- rbd_ard_code(c(rbd_data, "analysis:",
                         "  - id: A1", "    method: categorical", "    data: adae_sub", "    by: [TRT01A]",
                         "    variables: [SEX]",
                         "  - id: A2", "    method: categorical", "    data: adsl_old", "    by: [TRT01A]",
                         "    variables: [SEX]",
                         "content:", "  - table_plan: {cols: TRT01A}"))
  code <- paste(code, collapse = "
")
  # where: the row's condition; then: its R after the keys' steps
  i <- regexpr("adae_sub <- adae |>", code, fixed = TRUE)
  w <- regexpr("  filter(AESER == \"Y\") |>
  distinct(USUBJID, .keep_all = TRUE)", code, fixed = TRUE)
  expect_gt(i, 0L)
  expect_gt(w, i)
  # code: the whole row is its R
  expect_match(code, "adsl_old <- filter(ADSL, AGE >= 65)", fixed = TRUE)
})

test_that("SR0863 SR0864 an analysis item's where: !r and a custom item's code: !r reach the program", {
  code <- rbd_ard_code(c(rbd_data, "analysis:",
                         "  - id: A1", "    method: categorical", "    data: adsl_sub", "    by: [TRT01A]",
                         "    variables: [SEX]", "    where: !r AGE >= 18",
                         "  - id: A2", "    method: custom", "    data: adsl_sub", "    by: [TRT01A]",
                         "    code: !r cards::ard_summary(adsl_sub, variables = AGE)",
                         "content:", "  - table_plan: {cols: TRT01A}"))
  code <- paste(code, collapse = "
")
  expect_match(code, "filter(adsl_sub, AGE >= 18)", fixed = TRUE)
  expect_match(code, ".ard_a2 <- ard_summary(adsl_sub, variables = AGE) |>", fixed = TRUE)
})

test_that("SR0503 !r is not written in when: or derive:", {
  # when: a condition of the arguments, not R
  expect_error(tflspec:::.tr_derive(list(x = tfl_r("1 + 1")), list(), character(), "t/x"))
})

test_that("SR0517 the function dictionary holds rtfreporter's, cards', the figure packages' and tflspec's functions", {
  s <- tfl_schema()
  pkg <- vapply(s, function(e) e$package, "")
  expect_true(all(c("rtfreporter", "cards", "ggplot2", "ggsurvfit", "patchwork", "ggrepel", "tflspec") %in% pkg))
  rt <- names(s)[pkg == "rtfreporter"]
  expect_true(any(startsWith(rt, "plan_")) && any(startsWith(rt, "rtf_")))
  expect_true(any(startsWith(names(s)[pkg == "cards"], "ard_")))
})

test_that("SR0519 a function definition may carry the attributes of the table", {
  s <- tfl_schema()
  has <- function(a) any(vapply(s, function(e) !is.null(e[[a]]), NA))
  for (a in c("rank", "stage", "tier", "join", "first_arg_name", "returns")) expect_true(has(a), label = a)
  # print: unnamed is an argument's
  pr <- unlist(lapply(s, function(e) vapply(e$args %||% list(), function(x) {
    if (is.list(x)) as.character(x$print %||% NA_character_) else NA_character_
  }, "")))
  expect_true("unnamed" %in% pr)
})

test_that("SR0531 an argument's input is one of the five forms", {
  inp <- unique(c(unlist(lapply(c("plan_cells", "plan_labels", "plan_sort", "ard_summary"),
                                function(f) tfl_arg_defs(fn = f)$input)),
                  tfl_arg_defs(template = "tflspec_v1/t_summary")$input))
  expect_true(all(inp %in% c("pick", "text", "condition", "table", "r")))
  expect_true(all(c("pick", "text", "table") %in% inp))
})

test_that("SR0561 a marker's shape is named as in the table", {
  sh <- tflspec:::pp_shape_names
  expect_identical(unname(sh[c("circle", "square", "diamond", "triangle", "triangle_down")]),
                   c(21, 22, 23, 24, 25))
  expect_identical(unname(sh[c("x", "plus", "dot")]), c(4, 3, 16))
  expect_identical(unname(sh[c("solid_square", "solid_triangle", "star", "open_circle")]), c(15, 17, 8, 1))
  expect_identical(tflspec:::pp_shape_code("star", "circle"), 8)
})

test_that("SR0598 tfl_example_adam() gives sample ADaM data", {
  a <- tfl_example_adam()
  expect_true(all(c("ADSL", "ADTTE", "ADAE") %in% names(a)))
  expect_true(all(vapply(a, is.data.frame, NA)))
  expect_true("USUBJID" %in% names(a$ADSL))
})

test_that("SR0603 the classes of the table print a summary", {
  st <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  objs <- list(
    tfl_code = tfl_fig_design_code(tfl_fig_design(
      data = list(list(step = "read", dataset = "ADSL")),
      layers = list(list(layer = "point", x = "AGE", y = "TRTDURD")))),
    tfl_output = tfl_output("T-1", "table", template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table"))),
    tfl_item = tfl_item("plan_total", list(label = "All")),
    tfl_series = tfl_series_read("tflspec_v1"),
    tfl_review = tfl_review_spec(st),
    tfl_data_facts = tfl_data_facts(tfl_example_adam()),
    tfl_fig_design = tfl_fig_design(),
    tfl_listing_spec = tfl_listing_spec(data.frame(output_id = "L-1", dataset = "ADSL", sort = "USUBJID"),
                                        data.frame(output_id = "L-1", vars = "USUBJID")),
    tfl_define = tfl_read_define(system.file("extdata", "define", "define.xml", package = "tflspec")))
  for (k in names(objs)) {
    expect_s3_class(objs[[k]], k)
    expect_true(length(utils::capture.output(print(objs[[k]]))) > 0L, label = k)
  }
})

test_that("SR0875 derive: given is TRUE when the report SPEC wrote one of the arguments", {
  env <- list(a = 1, b = 2)
  e <- tflspec:::.tr_derive(list(ga = list(given = list("a")), gb = list(given = list("b"))), env,
                            c("a", "b"), "t/x", origins = c(a = "report", b = "template"))
  expect_true(e$ga)
  expect_null(e$gb)
})

# ---- on a series template (these requirements' tests once used a
# registered template, now in attic/) ------------------------------------

# A study with the package series copied and one t_summary report SPEC
# (spec/outputs/T-S.yml), `extra` lines after its template
rbd_series <- function(extra = character(), env = parent.frame()) {
  d <- withr::local_tempdir("reqd", .local_envir = env)
  write_study_yml(d, "study_id: RQ-1")
  suppressMessages(copy_series_templates(d, series = "tflspec_v1"))
  dir.create(file.path(d, "spec", "outputs"))
  f <- file.path(d, "spec", "outputs", "T-S.yml")
  writeLines(c("id: T-S", "kind: table", "label: Summary of Age", "template:",
               "  name: tflspec_v1/t_summary", "  population: SAF", "  by: TRT01A",
               "  continuous: [AGE]", "  categorical: [SEX]", extra), f)
  list(study = tfl_read_study_spec(d), output = tfl_read_output(f), file = f)
}
rbd_cards <- function(o, fn) Filter(function(it) identical(it$fn, fn), o$content)

test_that("SR0129 a template's denominator is its subjects row, adsl_sub, by default", {
  x <- rbd_series()
  ro <- tfl_resolve_output(x$output, x$study)
  expect_true("adsl_sub" %in% vapply(ro$ard$analysis_data, function(d) as.character(d$id), ""))
  expect_identical(unique(unlist(lapply(ro$ard$analyses, `[[`, "denominator"))), "adsl_sub")
})

test_that("SR0168 the paging arguments sit in the content step", {
  x <- rbd_series(c("content:", "  - plan_paginate_rows: {max_rows: 12}"))
  ro <- tfl_resolve_output(x$output, x$study)
  pr <- rbd_cards(ro, "plan_paginate_rows")
  expect_length(pr, 1L)
  expect_identical(pr[[1L]]$args$max_rows, 12L)
  expect_identical(pr[[1L]]$args$split, "group_safe")
})

test_that("SR0196 the report's label is the value of {OUTPUT_TITLE}", {
  x <- rbd_series()
  ro <- tfl_resolve_output(x$output, x$study)
  expect_identical(tfl_report_tokens(ro)[["OUTPUT_TITLE"]], "Summary of Age")
})

test_that("SR0198 SR0207 a report SPEC gives its template's arguments and adds cards; one resolved report", {
  x <- rbd_series(c("content:", "  - plan_paginate_rows: {max_rows: 12}"))
  expect_identical(x$output$template$name, "tflspec_v1/t_summary")
  expect_identical(x$output$template$args$categorical, "SEX")
  ro <- tfl_resolve_output(x$output, x$study)
  expect_s3_class(ro, "tfl_output")
  # the series' layers, the template's items and the report's own card, in one report
  from <- vapply(ro$content, function(it) as.character(it$from %||% NA), "")
  expect_true(all(c("defaults", "template:t_summary") %in% from))
  expect_identical(rbd_cards(ro, "plan_paginate_rows")[[1L]]$args$max_rows, 12L)
})

test_that("SR0200 a report SPEC writes its template's arguments flat in `template:`", {
  x <- rbd_series()
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(x$output, g)
  txt <- readLines(g, encoding = "UTF-8")
  expect_true(all(c("  name: tflspec_v1/t_summary", "  by: TRT01A") %in% txt))
  expect_false(any(grepl("^  args:", txt)))
})

test_that("SR0215 tfl_template_to_spec() turns a template report into one of function cards only when called", {
  x <- rbd_series()
  # read and resolved, the report keeps its template
  expect_identical(x$output$template$name, "tflspec_v1/t_summary")
  b <- tfl_template_to_spec(x$output, x$study)
  expect_false(identical(b$template$name, "tflspec_v1/t_summary"))
  expect_true(length(b$content) > 0L)
})

test_that("SR0221 tfl_set_report_set() writes the report's analysis set", {
  o <- tfl_output("T-2", "table", template = list(name = "tflspec_v1/t_summary", by = "TRT01A",
                                                  continuous = "AGE"))
  o2 <- tfl_set_report_set(o, "ITT")
  expect_identical(tfl_report_set(o2), "ITT")
  expect_identical(o2$template$args$population, "ITT")
})
