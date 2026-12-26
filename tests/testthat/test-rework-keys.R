# `content: rework:` takes source, object, steps and data; any other key stops
# when the report is read and is a finding of tfl_check_spec() (SR1337, spec
# 1-12-7).  The R of a misread rework was dropped without a word.

rw_report <- function(rework, extra = character()) {
  f <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "T-1.yml")
  writeLines(c("id: T-1", "kind: table", "template:", "  name: [tflspec_v1/page_standard, tflspec_v1/style_table]",
               "content:", rework, "  - table_plan:", "      cols: TRT01A", "      rows:", "        group: variable", extra), f)
  f
}
rw_err <- function(...) tryCatch(tfl_read_output(rw_report(...)), tflspec_spec_keys = function(e) e)

test_that("SR1337 `rework:` with `code:` stops and says to write the R under `steps:`", {
  e <- rw_err(c("  - rework:", "      data: ard", "      code: 'x <- 1'"))
  expect_s3_class(e, "tflspec_spec_keys")
  m <- conditionMessage(e)
  expect_match(m, "T-1.yml", fixed = TRUE)
  expect_match(m, "`content: rework: code`: not a key: write the R under `steps:`", fixed = TRUE)
  expect_match(m, "takes `source`, `object`, `steps`, `data`", fixed = TRUE)
})

test_that("SR1337 a misspelled key of `rework:` names the nearest; a map that is none and a wrong `source:` stop", {
  m <- conditionMessage(rw_err(c("  - rework:", "      source: ard", "      stepz: ['x <- 1']")))
  expect_match(m, "did you mean `content: rework: steps:`", fixed = TRUE)
  expect_match(conditionMessage(rw_err("  - rework: [a, b]")), "`content: rework`: is a map", fixed = TRUE)
  expect_match(conditionMessage(rw_err(c("  - rework:", "      source: files"))),
               "`source:` is one of `ard`, `dataset`, `code`", fixed = TRUE)
})

test_that("SR1337 the same stands in a plan_append part's `data:` and `content:`", {
  e <- rw_err(c("  - plan_append:", "      name: s", "      data: {source: ard, stepz: x}", "      content:",
                "        - rework: {code: x}"))
  expect_setequal(e$keys, c("content: plan_append: data: stepz", "content: rework: code"))
  expect_match(conditionMessage(e), "a part's `data:` in the report T-1 takes `source`, `object`, `dataset`, `steps`, `data`", fixed = TRUE)
})

test_that("SR1337 `dataset:` in a rework stops and points to `data: <a data row's id>`; in a part's own `data:` it works", {
  m <- conditionMessage(rw_err(c("  - rework: {source: dataset, dataset: ADAE}")))
  expect_match(m, "`content: rework: dataset`: not a key: name the data row that reads the dataset, `data: <a data row's id>`", fixed = TRUE)
  expect_no_error(tfl_read_output(rw_report(character(), c("  - plan_append:", "      name: s",
                                                           "      data: {source: dataset, dataset: ADAE}"))))
})

test_that("SR1337 the forms that are built are read: dataset + data, ard + object + steps, none", {
  for (rw in list(c("  - rework: {source: dataset, data: rec_sub}"),
                  c("  - rework:", "      source: ard", "      object: ard", "      steps: ['x <- 1']"),
                  c("  - rework: {object: ard, steps: ['x <- 1']}"), character())) {
    expect_no_error(tfl_read_output(rw_report(rw)))
  }
})

test_that("SR1337 tfl_check_spec() says it too, naming the report's file", {
  d <- withr::local_tempdir("rwk")
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE), d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("id: T-14-1-1", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_summary",
               "  population: SAF", "  by: TRT01A", "  continuous: [AGE]",
               "content:", "  - rework: {source: ard, stepz: ['x <- 1']}"), file.path(d, "outputs", "T-14-1-1.yml"))
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
  hit <- p[grepl("rework", p$item, fixed = TRUE), , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$level, "error")
  expect_match(hit$item, "T-14-1-1.yml", fixed = TRUE)
  expect_match(hit$message, "did you mean `content: rework: steps:`", fixed = TRUE)
})

test_that("SR1337 no shipped template, sample or fixture writes a key `rework:` does not take", {
  roots <- c(system.file(package = "tflspec"), testthat::test_path("fixtures"))
  files <- unlist(lapply(roots, list.files, pattern = "[.]ya?ml$", recursive = TRUE, full.names = TRUE))
  tags <- stats::setNames(rep(list(function(x) x), 5L), c("r", "series", "study", "unset", "fixed"))
  seen <- 0L
  walk <- function(x) {
    if (!is.list(x)) return(invisible())
    nm <- names(x)
    for (i in seq_along(x)) {
      if (!is.null(nm) && identical(nm[i], "rework")) {
        seen <<- seen + 1L
        expect_true(is.list(x[[i]]) && all(names(x[[i]]) %in% c("source", "object", "steps", "data")))
      }
      walk(x[[i]])
    }
  }
  for (f in files) walk(tryCatch(yaml::yaml.load_file(f, handlers = tags), error = function(e) NULL))
  expect_gt(seen, 5L)
})
