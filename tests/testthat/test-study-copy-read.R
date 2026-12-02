# A study reads its own copy of a series only (R/study_templates.R).  The copy
# is made by the test helper copy_series_templates() (tflplanner makes it in a
# real study).  Fictional names and data only.

stc_root <- function() {
  root <- tempfile("stc")
  dir.create(root)
  root
}

test_that("a study reads its own copy only; a template not copied stops with the next step", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- file.path(root, "STUDY-R")
  dir.create(st)
  write_study_yml(st, c("study_id: STUDY-R"))
  rep <- yaml::yaml.load(paste(c(
    "id: T-1", "kind: table",
    "template:", "  name: tflspec_v1/tflspec_summary", "  analysis:", "    by: TRT01A",
    "    continuous: [AGE]", "    categorical: [SEX]"), collapse = "\n"),
    handlers = tflspec:::.series_handlers())
  expect_error(tfl_template_resolve(rep, study = st), "tflspec_v1/tflspec_summary is not copied into the study")
  expect_error(tfl_template_resolve(rep, study = st),
               paste0("tflplanner::tfl_copy_templates(\"", normalizePath(st, winslash = "/"), "\", \"tflspec_v1/tflspec_summary\")"),
               fixed = TRUE)
  copy_series_templates(st, "tflspec_v1/tflspec_summary")
  set_series_values(st, "tflspec_v1", list(max_rows = 25L))
  f <- file.path(st, "spec", "series", "tflspec_v1", "templates", "tflspec_summary.yml")
  x <- readLines(f)
  x[x == "label: Summary"] <- "label: Summary of STUDY-R"
  writeLines(x, f)
  for (s in list(st, file.path(st, "study.yml"))) {
    out <- tfl_template_resolve(rep, study = s)
    expect_identical(attr(out, "args")$max_rows, 25L)
    expect_identical(attr(out, "origins")[["max_rows"]], "series")
    expect_identical(out$label, "Summary of STUDY-R")
  }
  # a study given as a list, without its folder: the package's series
  expect_identical(attr(tfl_template_resolve(rep, study = list()), "args")$max_rows, 30L)
  # a template of the study only (as)
  file.copy(file.path(st, "spec", "series", "tflspec_v1", "templates", "tflspec_summary.yml"),
            file.path(st, "spec", "series", "tflspec_v1", "templates", "summary_wide.yml"))
  # (a copy under a new name names itself so: name: is its file's name)
  f2 <- file.path(st, "spec", "series", "tflspec_v1", "templates", "summary_wide.yml")
  writeLines(sub("^name: tflspec_summary$", "name: summary_wide", readLines(f2)), f2)
  rep$template$name <- "tflspec_v1/summary_wide"
  expect_identical(attr(tfl_template_resolve(rep, study = st), "template"), "tflspec_v1/summary_wide")
  expect_true("by" %in% tfl_arg_defs(template = "tflspec_v1/summary_wide", study_dir = st)$name)
  expect_error(tfl_arg_defs(template = "tflspec_v1/summary_wide"), "no file")
  # the series.yml copy gone: no fall-back to the source
  unlink(file.path(st, "spec", "series", "tflspec_v1", "series.yml"))
  expect_error(tfl_template_resolve(rep, study = st), "series tflspec_v1 is not copied into the study")
})

test_that("study.yml series_settings: stops, naming the series and where the values go", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- file.path(root, "STUDY-S")
  dir.create(st)
  write_study_yml(st, c("study_id: STUDY-S", "series_settings:", "  tflspec_v1:", "    max_rows: 25",
               "  acme_v1:", "    total: true"))
  msg <- "tflspec_v1: move these values into .*spec/series/tflspec_v1/series.yml values: \\(tflplanner::tfl_series_values_set\\(\\)\\), after tflplanner::tfl_copy_templates\\(\\)"
  expect_error(tfl_read_study_spec(st), msg)
  expect_error(tfl_read_study_spec(st), "acme_v1: move these values")
  rep <- list(id = "T-1", kind = "table", template = list(name = "tflspec_v1/tflspec_summary"))
  expect_error(tfl_template_resolve(rep, study = st), msg)
  expect_error(tfl_template_resolve(rep, study = list(series_settings = list(tflspec_v1 = list(a = 1)))),
               "<study>/spec/series/tflspec_v1/series.yml")
})
