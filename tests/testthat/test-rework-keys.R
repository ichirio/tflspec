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
  expect_match(conditionMessage(e), "a part's `data:` in the report T-1 takes `source`, `object`, `dataset`, `data`, `population`, `where`, `sort`, `steps`", fixed = TRUE)
})

test_that("SR1337 `dataset`, `where`, `population` and `sort` in a rework each say to write a `data:` row and name its id", {
  for (k in c("dataset", "where", "population", "sort")) {
    m <- conditionMessage(rw_err(c("  - rework:", "      source: dataset", paste0("      ", k, ": x"))))
    expect_match(m, sprintf("`content: rework: %s`: not a key: records are kept by a `data:` row", k), fixed = TRUE, info = k)
    expect_match(m, "`rework: {source: dataset, data: <the row's id>}`", fixed = TRUE, info = k)
    # (the example row the user can copy)
    expect_match(m, "- {id: recs, from: ADLB, subjects_in: adsl_sub, where: 'PARAMCD == \"ALT\"', arrange: AVAL}", fixed = TRUE, info = k)
  }
})

test_that("SR1337 a part's own `data:` takes the keys its readers read, each of them does what it says", {
  skip_if_not_installed("haven")
  sp_fn <- tflspec:::.spec_part$fn
  # (read from a file: every key is taken)
  for (k in c("source: dataset", "object: ard", "dataset: ADLB", "data: rec", "population: ITT", "where: x > 1", "sort: AVAL", "steps: ['x <- 1']")) {
    expect_no_error(tfl_read_output(rw_report(character(), c(paste0("  - ", sp_fn, ":"), "      name: s",
                                                              paste0("      data: {", if (!startsWith(k, "source")) "source: dataset, ", k, "}")))), message = k)
  }
  # (and the code makes use of them)
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SP-3")
  copy_init_series(d)
  st <- tfl_read_study_spec(d)
  tp <- list(tfl_item("table_plan", list(cols = "AVISIT", rows = list(subject = tfl_r("~ \"{USUBJID}\"")), value = "AVAL")))
  code <- function(pd) {
    o <- spec_output("table", "T-LB",
      data = list(source = "dataset", dataset = "ADLB", population = "SAF"),
      ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF"))),
      content = c(tp, list(tfl_item(sp_fn, list(name = "high", data = pd, content = tp)))))
    paste(tfl_data_code(o, st, ard = FALSE)$adlb, collapse = "\n")
  }
  base <- code(list(source = "dataset", dataset = "ADLB"))
  expect_match(base, "adlb <- adlb", fixed = TRUE)
  expect_match(code(list(source = "dataset", dataset = "ADLB", where = tfl_r("ANRIND == \"HIGH\""))),
               "dplyr::filter(ANRIND == \"HIGH\")", fixed = TRUE)
  expect_match(code(list(source = "dataset", dataset = "ADLB", sort = "AVAL")), "dplyr::arrange(AVAL)", fixed = TRUE)
  expect_match(code(list(source = "dataset", dataset = "ADLB", steps = list(tfl_r("data$AVAL <- data$AVAL * 2")))),
               "data$AVAL <- data$AVAL * 2", fixed = TRUE)
  expect_false(identical(code(list(source = "dataset", dataset = "ADLB", population = "ITT")), base))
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
