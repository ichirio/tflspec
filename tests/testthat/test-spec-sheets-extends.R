# What a report extends goes through the sheets as its template (plan 23
# P10): the report row's `template` cell names the style of the study's
# series it is written on (`tflspec_v1/page_small | tflspec_v1/style_table`), always filled, and
# comes back as `template: {name: ...}`.  The row's `extends` and `pattern`
# cells are old forms (canon 11-12 :380, 12-01 :516): a filled one stops the
# conversion, naming its form.

# a study of fictional reports, one per style of the series
ex_study <- function(styles) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  unlink(file.path(d, "outputs"), recursive = TRUE)
  dir.create(file.path(d, "outputs"))
  ol <- readLines(file.path(src, "outputs", "T-14-1-1.yml"))
  for (id in names(styles)) {
    x <- sub("id: T-14-1-1", paste0("id: ", id), ol, fixed = TRUE)
    x <- sub("^template: .*$", paste0("template: {name: [", gsub(" [|] ", ", ", styles[[id]]), "]}"), x)
    writeLines(x, file.path(d, "outputs", paste0(id, ".yml")))
  }
  d
}

# (as the report sheet's cell writes them)
ex_styles <- list("T-std" = "tflspec_v1/page_standard | tflspec_v1/style_table",
                  "T-small" = "tflspec_v1/page_small | tflspec_v1/style_table")

ex_tpl <- function(d, id) tfl_read_outputs(d)[[id]]$template

ex_roundtrip <- function(d) {
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  to <- withr::local_tempdir(.local_envir = parent.frame())
  copy_series_templates(to, series = "tflspec_v1")
  suppressMessages(tfl_yaml_from_sheets(sh, to))
  list(sheets = sh, dir = to)
}

test_that("a report's style is its template cell, and comes back as written", {
  d <- ex_study(ex_styles)
  rt <- ex_roundtrip(d)
  rp <- rt$sheets$table$report
  for (id in names(ex_styles)) {
    expect_identical(rp$template[rp$output_id %in% id], ex_styles[[id]], info = id)
    expect_identical(ex_tpl(rt$dir, id), ex_tpl(d, id), info = id)
  }
  # (no extends or pattern cell is written)
  expect_true(all(is.na(rp$extends[rp$output_id %in% names(ex_styles)])))
  expect_true(all(is.na(rp$pattern[rp$output_id %in% names(ex_styles)])))
})

test_that("an extends or pattern cell stops the conversion: an old form", {
  d <- ex_study(ex_styles)
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  run <- function(s) suppressMessages(tfl_yaml_from_sheets(s, to, overwrite = TRUE))
  set <- function(s, col, id, v) {
    s$table$report[[col]][s$table$report$output_id %in% id] <- v
    s
  }
  for (v in c("none", "defaults", "content=none")) {
    e <- tryCatch(run(set(sh, "extends", "T-std", v)), error = function(e) e)
    expect_s3_class(e, "tflspec_old_form")
    expect_identical(e$form, "report_extends")
    expect_match(conditionMessage(e), "T-std", fixed = TRUE)
  }
  # a pattern cell: the sheets' own check stops it first (the conversion's
  # old-form stop, sheet_pattern, is behind it)
  expect_error(run(set(sh, "pattern", "T-std", "small_table")), "no page pattern of that name")
  # the sheets as written convert
  expect_no_error(run(sh))
})
