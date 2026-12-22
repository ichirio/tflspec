# A report asked for by its id is read from its own file (#1459 review, item 3):
# another report's broken file stops nothing, the study's reports are not all
# read for one, and every change around the report is seen on the next read.
# The per-file keep compares each file's path, size and the md5 of its bytes
# (.files_stamp()), and those of the study's spec folder: a change within the
# same second at the same size is seen.

ro_view <- function(d, id = "X-t_dm_baseline") {
  st <- tfl_read_study_spec(d)
  o <- tflspec:::.read_one_output(id, d)
  list(st = rlang::hash(unclass(st)), o = rlang::hash(unclass(o)),
       r = rlang::hash(unclass(tfl_resolve_output(o, st))))
}
ro_edit <- function(path, from, to) {
  x <- readLines(path, encoding = "UTF-8")
  expect_true(any(grepl(from, x, fixed = TRUE)), label = paste(basename(path), from))
  writeLines(sub(from, to, x, fixed = TRUE), path)
}

test_that("one report is read alone: no other file is read, a broken one stops nothing, its own error names its file", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  out <- file.path(d, "spec", "outputs")
  writeLines(c("id: X-broken", "kind: table", "label: [unclosed"), file.path(out, "X-broken.yml"))
  testthat::local_mocked_bindings(tfl_read_outputs = function(...) stop("every report was read"))
  o <- tflspec:::.read_one_output("X-t_dm_baseline", d)
  expect_identical(o$id, "X-t_dm_baseline")
  e <- tryCatch(tflspec:::.read_one_output("X-broken", d), error = function(e) conditionMessage(e))
  expect_match(e, "X-broken.yml", fixed = TRUE)
  # (an id with no file of its name: the caller reads them all)
  expect_null(tflspec:::.read_outputs_some(d, "X-no-such"))
})

test_that("a change around the report is seen on the next read of it, in the same session and at once", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  sp <- file.path(d, "spec")
  tp <- file.path(sp, "series", "tflspec_v1", "templates")
  v0 <- ro_view(d)
  step <- function(what, f) {
    f()
    v1 <- ro_view(d)
    expect_false(identical(v1, v0), label = what)
    v0 <<- v1
    invisible(v1)
  }
  # (the report's own file: a text of the same size, written at once)
  step("the report's file, the same size", function() {
    ro_edit(file.path(sp, "outputs", "X-t_dm_baseline.yml"), "label: t_dm_baseline", "label: t_dm_baselinf")
  })
  step("study.yml: the title, the same size", function() ro_edit(file.path(d, "study.yml"), "title: SAMPLE-1", "title: SAMPLE-2"))
  step("study.yml: a token", function() {
    y <- readLines(file.path(d, "study.yml"), encoding = "UTF-8")
    writeLines(c(y, "tokens:", "  VER: 1.10"), file.path(d, "study.yml"))
  })
  step("defaults.yml: a code list", function() {
    y <- readLines(file.path(sp, "defaults.yml"), encoding = "UTF-8")
    writeLines(c(y, "codelists:", "  ROTEST: [{value: A, label: Aa}]"), file.path(sp, "defaults.yml"))
  })
  step("options.yml, the same size", function() ro_edit(file.path(sp, "options.yml"), "STATUS: DRAFT", "STATUS: DRAFU"))
  step("data.yml: a population", function() {
    ro_edit(file.path(sp, "data.yml"), "label: All subjects (every subject of ADSL)",
            "label: All subjects (every subject of ADSL)\n  - {id: ROPOP, dataset: ADSL, label: Ro set}")
  })
  step("the template's file", function() ro_edit(file.path(tp, "t_dm_baseline.yml"), "default: ADSL", "default: ADLB"))
  step("its parent template", function() {
    ro_edit(file.path(tp, "t_summary.yml"), "default: !series max_rows_t_summary", "default: 31")
  })
  step("a style the template names", function() ro_edit(file.path(tp, "style_table.yml"), "row_label: 40", "row_label: 41"))
  step("its page style", function() ro_edit(file.path(tp, "page_standard.yml"), "orientation: landscape", "orientation: portrait"))
  # (a report that is gone, a second file of the same id, a file renamed)
  out <- file.path(sp, "outputs")
  f <- file.path(out, "X-t_dm_baseline.yml")
  file.copy(f, file.path(out, "X-again.yml"))
  expect_error(tflspec:::.read_one_output("X-t_dm_baseline", d), "is in two files", fixed = TRUE)
  file.remove(file.path(out, "X-again.yml"))
  file.rename(f, file.path(out, "X-renamed.yml"))
  expect_identical(tflspec:::.read_one_output("X-t_dm_baseline", d)$id, "X-t_dm_baseline")
  file.remove(file.path(out, "X-renamed.yml"))
  expect_null(tflspec:::.read_one_output("X-t_dm_baseline", d))
})
