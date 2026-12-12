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
  writeLines(c("id: T-R", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", lines),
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
  file.copy(list.files(file.path(tfl_series_dir("tflspec_v1"), "templates"), "^standard.*[.]yml$",
                       full.names = TRUE), file.path(d, "templates"))
  writeLines(c(paste0("name: ", tpl), "label: A table", "extends: [standard_letter, standard_table_style]",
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
                  tfl_arg_defs(template = "tflspec_v1/tflspec_summary")$input))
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
    tfl_code = tfl_fig_km(),
    tfl_output = tfl_output("T-1", "table", template = list(name = c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style"))),
    tfl_item = tfl_item("plan_total", list(label = "All")),
    tfl_series = tfl_series_read("tflspec_v1"),
    tfl_review = tfl_review_spec(st),
    tfl_data_facts = tfl_data_facts(tfl_example_adam()),
    tfl_fig_design = tfl_fig_design(),
    tfl_fig_spec = tfl_example_fig_spec(),
    tfl_listing_spec = tfl_listing_spec(data.frame(output_id = "L-1", dataset = "ADSL", sort = "USUBJID"),
                                        data.frame(output_id = "L-1", vars = "USUBJID")),
    tfl_define = tfl_read_define(system.file("extdata", "define", "define.xml", package = "tflspec")))
  for (k in names(objs)) {
    expect_s3_class(objs[[k]], k)
    expect_true(length(utils::capture.output(print(objs[[k]]))) > 0L, label = k)
  }
})

test_that("SR0601 a figure code function writes its R script to the file given", {
  f <- withr::local_tempfile(fileext = ".R")
  code <- tfl_fig_km(file = f)
  expect_true(file.exists(f))
  expect_identical(readLines(f, warn = FALSE), as.character(unlist(strsplit(code, "\n", fixed = TRUE))))
})

test_that("SR0408 tflspec.data_expr and tflspec.fig_path set the code's data and where it saves", {
  withr::local_options(tflspec.data_expr = "adam_data${ds}", tflspec.fig_path = "file.path(\"figs\", \"{plot_id}.png\")")
  code <- paste(tfl_fig_km(), collapse = "\n")
  expect_match(code, "adtte <- adam_data$adtte", fixed = TRUE)
  expect_match(code, "file.path(\"figs\", \"km.png\")", fixed = TRUE)
})

test_that("SR0875 derive: given is TRUE when the report SPEC wrote one of the arguments", {
  env <- list(a = 1, b = 2)
  e <- tflspec:::.tr_derive(list(ga = list(given = list("a")), gb = list(given = list("b"))), env,
                            c("a", "b"), "t/x", origins = c(a = "report", b = "template"))
  expect_true(e$ga)
  expect_null(e$gb)
})
