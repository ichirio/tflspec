# The source datasets of a template (SR1285, SR1286, SR1298): a param of every
# layout template, and one for its subjects where it reads records too, written
# in a report and in a report template even at its default.

sd_dir <- function() file.path(tfl_series_dir("tflspec_v1"), "templates")

# a template file's params that pick a study dataset
sd_params <- function(name) {
  d <- tfl_arg_defs(template = paste0("tflspec_v1/", name))
  d[vapply(d$choices, identical, NA, "study_data"), ]
}

sd_read <- function(name) {
  yaml::read_yaml(file.path(sd_dir(), paste0(name, ".yml")), handlers = list(r = as.character))
}

sd_names <- function() {
  f <- sub("[.]yml$", "", list.files(sd_dir(), "[.]yml$"))
  f[!grepl("^(page|style)_", f)]
}

test_that("SR1285 every layout template takes its source dataset as `from`", {
  for (nm in sd_names()) {
    d <- sd_params(nm)
    expect_identical(d$name[[1L]], "from", info = nm)
    # and a data row reads it
    y <- sd_read(nm)
    if (is.list(y$data)) {
      expect_true("{from}" %in% unlist(lapply(y$data, `[[`, "from")), info = nm)
    }
  }
  dflt <- function(nm) sd_params(nm)$default[[1L]]
  expect_identical(dflt("t_summary"), "ADSL")
  for (nm in c("f_km", "f_km_fn", "f_forest_hr")) expect_identical(dflt(nm), "ADTTE", info = nm)
})

test_that("SR1298 a template of records and subjects takes the subjects' dataset as `subject_from`", {
  of_subjects <- c("t_summary", "t_dm_baseline", "t_disposition", "sample_dm_fn", "sample_dm_rows")
  for (nm in sd_names()) {
    d <- sd_params(nm)
    if (nm %in% of_subjects) {
      expect_identical(d$name, "from", info = nm)
      next
    }
    expect_identical(d$name, c("from", "subject_from"), info = nm)
    expect_identical(d$default[[2L]], "ADSL", info = nm)
    y <- sd_read(nm)
    if (!is.list(y$data)) next
    row <- Filter(function(x) identical(x$id, "adsl_sub"), y$data)
    expect_identical(row[[1L]]$from, "{subject_from}", info = nm)
  }
  # the report's data row reads it, the records' row is the same
  data_of <- function(args) {
    tfl_template_resolve(list(id = "T-1", kind = "table", template = c(
      list(name = "tflspec_v1/t_hierarchy", by = "TRT01A"), args)))$ard$analysis_data
  }
  was <- data_of(list())
  now <- data_of(list(subject_from = "ADSLX"))
  expect_identical(now[[1L]]$from, "ADSLX")
  expect_identical(was[[1L]]$from, "ADSL")
  expect_identical(now[-1L], was[-1L])
})

test_that("SR1285 `from` is the dataset the report's data row reads", {
  rows <- function(args) {
    r <- tfl_template_resolve(list(id = "T-1", kind = "table", template = c(
      list(name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A", continuous = "AGE"), args)))
    r$ard$analysis_data[[1L]]$from
  }
  expect_identical(rows(list()), "ADSL")
  expect_identical(rows(list(from = "ADSLX")), "ADSLX")
})

test_that("SR1286 tfl_output() writes the source dataset, its default too", {
  made <- function(args, ...) {
    tfl_output("T-1", "table", template = c(list(name = "tflspec_v1/t_summary"), args), ...)
  }
  o <- made(list(population = "SAF", by = "TRT01A"))
  expect_identical(o$template$args, list(from = "ADSL", population = "SAF", by = "TRT01A"))
  # a value given stays, in its place
  o2 <- made(list(by = "TRT01A", from = "ADSLX"))
  expect_identical(o2$template$args, list(by = "TRT01A", from = "ADSLX"))
  # the subjects' dataset goes beside the records' one the report gives
  o3 <- tfl_output("T-4", "table", template = list(
    name = "tflspec_v1/t_by_visit", population = "SAF", from = "ADLB", by = "TRT01A"))
  expect_named(o3$template$args, c("population", "from", "subject_from", "by"))
  # the file says it, and a file without it is read as it is
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  expect_true("  from: ADSL" %in% readLines(f))
  writeLines(setdiff(readLines(f), "  from: ADSL"), f)
  expect_null(tfl_read_output(f)$template$args$from)
  # a dataset with no default is not written, and a style has none
  expect_identical(tfl_output("T-2", "table", template = list(name = "tflspec_v1/t_by_visit"))$template$args,
                   list(subject_from = "ADSL"))
  expect_null(tfl_output("T-3", "table", template = list(
    name = c("tflspec_v1/page_standard", "tflspec_v1/style_table")))$template$args)
})

test_that("SR1286 the default is the study's copy of the template's", {
  st <- withr::local_tempdir("sd")
  writeLines(c("spec_version: 3", "study_id: STUDY-SD"), file.path(st, "study.yml"))
  copy_series_templates(st, series = "tflspec_v1")
  f <- list.files(st, "^t_summary[.]yml$", recursive = TRUE, full.names = TRUE)
  x <- readLines(f, encoding = "UTF-8")
  at <- which(x == "    default: ADSL")
  expect_length(at, 1L)
  x[at] <- "    default: ADSLX"
  writeLines(x, f, useBytes = TRUE)
  o <- tfl_output("T-1", "table", study = st,
                  template = list(name = "tflspec_v1/t_summary", by = "TRT01A"))
  expect_identical(o$template$args$from, "ADSLX")
})

test_that("SR1286 a report template writes the source dataset in its definition", {
  for (nm in sd_names()) {
    y <- sd_read(nm)
    up <- y$extends
    if (length(up) != 1L || grepl("^(page|style)_", up)) next
    d <- sd_params(up)
    for (i in seq_len(nrow(d))) {
      got <- y$params[[d$name[[i]]]]$default
      # (a layout with no default for it, `from` of t_event and t_by_visit: the report template gives one)
      if (is.null(d$default[[i]])) expect_true(is.character(got) && length(got) == 1L, info = paste(nm, d$name[[i]]))
      else expect_identical(got, d$default[[i]], info = paste(nm, d$name[[i]]))
    }
  }
})

test_that("SR1299 the bundled templates' sample values", {
  d <- tfl_arg_defs(template = "tflspec_v1/t_dm_baseline")
  smp <- function(d, p) d$sample[[match(p, d$name)]]
  expect_identical(smp(d, "continuous"), c("AGE", "HEIGHTBL"))
  expect_identical(smp(d, "categorical"), c("SEX", "RACE"))
  e <- smp(tfl_arg_defs(template = "tflspec_v1/t_event"), "events")
  expect_identical(vapply(e, `[[`, "", "id"), c("ANY", "SER"))
  # (the dataset its two rows read)
  expect_identical(smp(tfl_arg_defs(template = "tflspec_v1/t_event"), "from"), "ADAE")
  expect_identical(e[[1L]]$where, tfl_r('TRTEMFL == "Y"'))
  # (the group variable and a listing's columns: none, in any template)
  for (f in list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"), "[.]yml$")) {
    d <- tfl_arg_defs(template = paste0("tflspec_v1/", sub("[.]yml$", "", f)))
    expect_true(all(lengths(d$sample[d$name %in% c("by", "columns")]) == 0L), info = f)
  }
  # a new full report with only what has no sample resolves
  made <- function(nm) {
    o <- tfl_output("T-1", "table", template = list(
      name = paste0("tflspec_v1/", nm), population = "SAF", by = "TRT01A"))
    tfl_template_resolve(tfl_report_params(o, sample = TRUE))
  }
  expect_length(made("t_summary")$ard$analyses, length(made("t_dm_baseline")$ard$analyses))
  expect_match(paste(deparse(made("t_event")[c("ard", "content")]), collapse = " "), "Any serious TEAE", fixed = TRUE)
})
