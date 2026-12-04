# A study of several series (canon 12-04, tfl_dev f978d62 / c6d2d4d): one or
# more copied series, no main series; each report's series is its
# template's, `<series>/<template>` (#1076).

# A study that copies tflspec_v1 and, when `two`, the same series as
# tflspec_v2; `size1` / `size2` the font size each series' `standard` page
# says (NULL: none)
ss_study <- function(root, two = TRUE, size1 = NULL, size2 = NULL) {
  st <- file.path(root, "STUDY-SS")
  dir.create(st)
  write_study_yml(st, c("study_id: STUDY-SS"))
  copy_series_templates(st, series = "tflspec_v1")
  if (two) {
    src <- file.path(root, "src")
    dir.create(src)
    file.copy(system.file("series", "tflspec_v1", package = "tflspec"), src, recursive = TRUE)
    file.rename(file.path(src, "tflspec_v1"), file.path(src, "tflspec_v2"))
    f <- file.path(src, "tflspec_v2", "series.yml")
    writeLines(sub("^name: tflspec_v1$", "name: tflspec_v2", readLines(f)), f)
    copy_series_templates(st, series = "tflspec_v2", dir = src)
  }
  size <- function(series, n) {
    if (is.null(n)) return(invisible())
    f <- file.path(tflspec:::.study_series_root(st), series, "templates", "standard.yml")
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    i <- grep("^  rtf_tables:", x)
    writeLines(append(x, sprintf("  rtf_style: {font_size_half_points: %d}", n), i), f, useBytes = TRUE)
  }
  size("tflspec_v1", size1)
  if (two) size("tflspec_v2", size2)
  st
}

ss_report <- function(series, id = "T-1") {
  tfl_output(id, "table", template = list(name = paste0(series, "/standard_table")))
}

test_that("a study of two series writes each series' header and footer, named by series", {
  root <- tempfile("ss")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  s <- tfl_read_study_spec(ss_study(root))
  code <- tflspec:::.study_setup_code(s)
  for (ser in c("tflspec_v1", "tflspec_v2")) {
    expect_true(any(grepl(sprintf("^header_%s_standard <- rtf_header[(]", ser), code)))
    expect_true(any(grepl(sprintf("^footer_%s_standard <- rtf_footer[(]", ser), code)))
  }
  expect_false(any(grepl("^header_standard <- ", code)))
  # each report names its own series' objects
  for (ser in c("tflspec_v1", "tflspec_v2")) {
    sp <- tflspec:::.page_split(ss_report(ser), s)
    expect_identical(sp$band_obj$header, sprintf("header_%s_standard", ser))
    expect_identical(sp$band_obj$footer, sprintf("footer_%s_standard", ser))
  }
  # (a report on a registry template names no series: with two, it stops)
  expect_error(tflspec:::.report_series(tfl_output("T-9", "table", template = list(name = "demog")), s),
               "copies 2 series")
})

test_that("a study of one series keeps the objects' names without the series", {
  root <- tempfile("ss")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  s <- tfl_read_study_spec(ss_study(root, two = FALSE))
  code <- tflspec:::.study_setup_code(s)
  expect_true(any(grepl("^header_standard <- rtf_header[(]", code)))
  expect_identical(tflspec:::.page_split(ss_report("tflspec_v1"), s)$band_obj$header, "header_standard")
})

test_that("the setup gives a size only when every series' standard page says it", {
  root <- tempfile("ss")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  opt <- tflspec:::.page_options[["font_size_half_points"]]
  # the same size: the setup's, and no report says it
  s <- tfl_read_study_spec(ss_study(root, size1 = 20L, size2 = 20L))
  expect_identical(tflspec:::.study_setup_look(s)[[opt]], 20L)
  expect_true(any(grepl(opt, tflspec:::.study_setup_code(s), fixed = TRUE)))
  expect_true("font_size_half_points" %in% tflspec:::.page_split(ss_report("tflspec_v2"), s)$page_study)
  # two sizes: no setup size; each report says its own
  unlink(file.path(root, c("STUDY-SS", "src")), recursive = TRUE)
  s <- tfl_read_study_spec(ss_study(root, size1 = 18L, size2 = 20L))
  expect_null(tflspec:::.study_setup_look(s)[[opt]])
  expect_false(any(grepl(opt, tflspec:::.study_setup_code(s), fixed = TRUE)))
  for (ser in c("tflspec_v1", "tflspec_v2")) {
    expect_false("font_size_half_points" %in% tflspec:::.page_split(ss_report(ser), s)$page_study)
  }
})

test_that("the sheets of a study of two series are written", {
  root <- tempfile("ss")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  s <- tfl_read_study_spec(ss_study(root))
  outs <- list(`T-1` = ss_report("tflspec_v1", "T-1"), `T-2` = ss_report("tflspec_v2", "T-2"))
  expect_no_error(suppressMessages(tfl_sheets_from_spec(s, outs)))
})
