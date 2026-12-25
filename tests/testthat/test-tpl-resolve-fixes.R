# Fixes of the spec-v3 review (Codex items 2, 4, 6, 7): a report's analysis row
# by id with no method, the report's cards over the template's before the
# plan_labels are joined, an empty report content, the series.yml beside the
# template's own series folder.  The series is `cxs`, written here.

cx_styles <- function() {
  file.path(system.file("series", "tflspec_v1", "templates", package = "tflspec"),
            c("page_standard.yml", "style_table.yml"))
}
cx_series <- function(root, name = "cxs", series_yml = TRUE, templates = list(), missing_label = NULL) {
  d <- file.path(root, name)
  dir.create(file.path(d, "templates"), recursive = TRUE, showWarnings = FALSE)
  if (series_yml) {
    sy <- readLines(system.file("series", "tflspec_v1", "series.yml", package = "tflspec"), warn = FALSE)
    sy <- sub("^name: tflspec_v1$", paste0("name: ", name), sy)
    if (!is.null(missing_label)) sy <- sub("^  missing_label: .*$", paste0("  missing_label: ", missing_label), sy)
    writeLines(sy, file.path(d, "series.yml"))
  }
  if (length(templates)) {
    file.copy(cx_styles(), file.path(d, "templates"))
    for (n in names(templates)) writeLines(templates[[n]], file.path(d, "templates", paste0(n, ".yml")))
  }
  invisible(d)
}
cx_base <- c(
  "data:", "  - id: adsl_sub", "    from: ADSL",
  "analysis:",
  "  - id: CAT", "    method: categorical", "    data: adsl_sub", "    by: [TRT01A]",
  "    variables: [SEX, AGEGR1]", "    statistics: [n, N, p]",
  "  - id: CI", "    method: ard_categorical_ci", "    data: adsl_sub", "    by: [TRT01A]",
  "    variables: [SEX]")
cx_two <- c("name: two", "label: Two labels", "extends: [page_standard, style_table]", cx_base,
            "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
            "  - id: labA", "    plan_labels: {AGE: Age A, SEX: Sex A}",
            "  - id: labB", "    plan_labels: {AGE: Age B}")
cx_rd <- function(lines) {
  f <- tempfile(fileext = ".yml")
  writeLines(lines, f)
  tflspec:::.series_read_yaml(f)
}
cx_labs <- function(o) {
  fn <- vapply(o$content, function(it) it$fn, "")
  lapply(o$content[fn == "plan_labels"], function(it) it$args)
}
# a label of a variable: the arguments' key, or under `variable` (a heading, as every path writes it)
cx_lab <- function(a, v) a[[v]] %||% a$variable[[v]]
cx_study <- list(settings = list(output_path = "output/tfl"))
cx_head <- function(id, template) c(paste0("id: ", id), "kind: table", "label: x", "template:", paste0("  name: ", template))

test_that("a report's analysis row by id with a method's argument only reads, and the fold gives it the template's method", {
  root <- withr::local_tempdir()
  cx_series(root, templates = list(two = cx_two))
  withr::local_options(tflspec.series_dir = root)
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c(cx_head("T-2", "cxs/two"), "analysis:", "  - id: CI", "    conf.level: 0.9"), f)
  o <- tfl_read_output(f)
  r <- tfl_template_resolve(tflspec:::.output_to_list(o), study = cx_study)
  a <- Filter(function(a) identical(a$id, "CI"), r$ard$analyses)[[1L]]
  expect_identical(a$method, "ard_categorical_ci")
  expect_identical(a$conf.level %||% a$args$conf.level, 0.9)
  # (a row with its method still has its keys checked; a key of no method stops)
  writeLines(c(cx_head("T-2", "cxs/two"), "analysis:", "  - id: CI",
               "    method: ard_categorical_ci", "    nonsense_key: 1"), f)
  expect_error(tfl_read_output(f), "not a key")
})

test_that("a report's card by id replaces or takes away one of the template's plan_labels cards", {
  root <- withr::local_tempdir()
  cx_series(root, templates = list(two = cx_two))
  withr::local_options(tflspec.series_dir = root)
  rs <- function(...) tfl_template_resolve(cx_rd(c(cx_head("T-4", "cxs/two"), ...)), study = cx_study)
  # (no report cards: the two joined, the later AGE wins)
  l <- cx_labs(rs())
  expect_length(l, 1L)
  expect_identical(cx_lab(l[[1L]], "AGE"), "Age B")
  # (labB taken away by its id)
  l <- cx_labs(rs("content:", "  - id: labB", "    plan_labels: !unset"))
  expect_length(l, 1L)
  expect_identical(cx_lab(l[[1L]], "AGE"), "Age A")
  # (labB replaced by the report's)
  l <- cx_labs(rs("content:", "  - id: labB", "    plan_labels: {AGE: Age R}"))
  expect_length(l, 1L)
  expect_identical(cx_lab(l[[1L]], "AGE"), "Age R")
  expect_identical(cx_lab(l[[1L]], "SEX"), "Sex A")
})

test_that("a template's `content: !r` stays when the report has no content, also through a tfl_output", {
  root <- withr::local_tempdir()
  cx_series(root, templates = list(rscript = c("name: rscript", "label: R content", "extends: [page_standard, style_table]",
                                               cx_base, "content: !r list(tflspec::table_plan(cols = 'TRT01A'))")))
  withr::local_options(tflspec.series_dir = root)
  rp <- cx_rd(cx_head("T-6", "cxs/rscript"))
  expect_s3_class(tfl_template_resolve(rp, study = cx_study)$content, "tfl_r")
  o <- tflspec:::.output_from_list(rp)
  expect_s3_class(tfl_template_resolve(o, study = cx_study)$content, "tfl_r")
})

test_that("`!series` values come from the series.yml beside the template's own series folder", {
  rA <- withr::local_tempdir()
  rB <- withr::local_tempdir()
  cx_series(rA, name = "cxs2", missing_label = "FROM-A")
  tB <- c("name: sev", "label: Series value", "extends: [page_standard, style_table]", cx_base,
          "params:", "  ml: {type: string, input: text, default: !series missing_label, step: content, tier: other, description: x}",
          "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
          "  - plan_labels: {SEX: '{ml}'}")
  dB <- cx_series(rB, name = "cxs2", series_yml = FALSE, templates = list(sev = tB))
  withr::local_options(tflspec.series_dir = c(rA, rB))
  rp <- cx_rd(cx_head("T-7", "cxs2/sev"))
  # (B holds the template and no series.yml: stops, naming the file; A's is not read)
  expect_error(tfl_template_resolve(rp, study = cx_study), "no series.yml beside cxs2/sev")
  sy <- readLines(system.file("series", "tflspec_v1", "series.yml", package = "tflspec"), warn = FALSE)
  sy <- sub("^name: tflspec_v1$", "name: cxs2", sy)
  writeLines(sub("^  missing_label: .*$", "  missing_label: FROM-B", sy), file.path(dB, "series.yml"))
  expect_identical(cx_lab(cx_labs(tfl_template_resolve(rp, study = cx_study))[[1L]], "SEX"), "FROM-B")
})

test_that("SR0869 SR0461 a report adds data and analysis rows to the template's, and a row of the same id replaces it", {
  root <- withr::local_tempdir()
  cx_series(root, templates = list(two = cx_two))
  withr::local_options(tflspec.series_dir = root)
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c(cx_head("T-2", "cxs/two"),
               "data:", "  - id: adsl_sub", "    from: ADSL", "    population: ITT",
               "  - id: adsl_all", "    from: ADSL",
               "analysis:",
               "  - id: CAT", "    method: categorical", "    data: adsl_sub", "    by: [ARM]", "    variables: [SEX]",
               "  - id: NEW", "    method: categorical", "    data: adsl_all", "    by: [ARM]", "    variables: [RACE]"), f)
  r <- tfl_template_resolve(tflspec:::.output_to_list(tfl_read_output(f)), study = cx_study)
  ids <- function(x) vapply(x, function(a) a$id, "")
  # data: the template's row replaced (same id), the report's new one added
  expect_setequal(ids(r$ard$analysis_data), c("adsl_sub", "adsl_all"))
  expect_identical(Filter(function(a) a$id == "adsl_sub", r$ard$analysis_data)[[1L]]$population, "ITT")
  # analysis: the template's CAT replaced, its CI kept, the report's NEW added
  expect_setequal(ids(r$ard$analyses), c("CAT", "CI", "NEW"))
  cat1 <- Filter(function(a) a$id == "CAT", r$ard$analyses)[[1L]]
  expect_identical(unlist(cat1$by), "ARM")
  expect_identical(unlist(cat1$variables), "SEX")
})
