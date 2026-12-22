# A report's `data:` is data rows only (spec 1-10-1-1, SR1336; #1268): the
# map form is not read, and tfl_check_spec() says so once (1-12-7-2, SR1339)

test_that("a figure's or a table's data map is one check error on `data` (SR1339)", {
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  d <- withr::local_tempdir()
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  out <- file.path(d, "outputs")
  writeLines(c("id: F-9", "kind: figure", "label: x",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "data:", "  source: code", "  steps: [{step: read, dataset: ADSL}]",
               "content: []"), file.path(out, "F-9.yml"))
  ck <- tfl_check_spec(d)
  r <- ck[ck$output_id %in% "F-9", , drop = FALSE]
  expect_identical(nrow(r), 1L)
  expect_identical(r$item, "data")
  expect_identical(r$level, "error")
  expect_match(r$message, "data must be a list of data rows; the map form", fixed = TRUE)
  # the reader stops on it, as on a listing's (the old-form line)
  expect_error(tfl_read_output(file.path(out, "F-9.yml")), class = "tflspec_old_form")
})

test_that("an old design's steps convert to data rows and analysis items, no map (SR1336)", {
  steps <- list(list(step = "read", dataset = "ADTTE"), list(step = "param", value = "TTDE"),
                list(step = "survfit", name = "fit", time = "AVAL", censor = "CNSR", by = "TRT01A"))
  x <- .fig_steps_as_rows(steps, population = "SAF")
  o <- tfl_output("F-1", "figure", data = x$data, ard = list(analyses = x$analysis),
                  template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_figure")))
  expect_null(names(o$data))
  expect_identical(vapply(o$data, function(r) r$id, ""), c("adsl_sub", "adtte_sub"))
  expect_identical(o$data[[2]]$subjects_in, "adsl_sub")
  expect_identical(as.character(o$data[[2]]$where), "PARAMCD == \"TTDE\"")
  fit <- o$ard$analyses[[1]]
  expect_identical(c(fit$id, fit$type, fit$data), c("fit", "model", "adtte_sub"))
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  expect_false(any(grepl("source:|steps:", readLines(f))))
  back <- tfl_read_output(f)
  expect_identical(vapply(back$data, function(r) r$id, ""), c("adsl_sub", "adtte_sub"))
})

test_that("tfl_content_source() says whether the content reads the ARD or records (SR1338)", {
  l <- tfl_output("L-1", "listing", template = NULL, data = list(source = "dataset", data = "adae_sub"),
                  ard = list(analysis_data = list(list(id = "adae_sub", from = "ADAE"))))
  expect_identical(tfl_content_source(l), list(kind = "records", data = "adae_sub"))
  t <- tfl_output("T-1", "table", template = NULL)
  expect_identical(tfl_content_source(t), list(kind = "ard", data = "ard"))
})

test_that("a figure's content reads its rows' and items' ids: the check knows them, ARS skips the items (#1268)", {
  # (programs-family's sample: F-14-2-3's km layers read `fit`, a type: model
  # item; F-14-2-4's read `est`, a type: value item -- neither has a method)
  src <- test_path("fixtures", "programs-family", "study", "sample")
  d <- file.path(withr::local_tempdir(), "s")
  dir.create(d)
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  ck <- suppressWarnings(tfl_check_spec(d, adam = FALSE))
  f <- ck[ck$output_id %in% c("F-14-2-3", "F-14-2-4"), , drop = FALSE]
  expect_false(any(grepl("no fit named|no data or statistics named|no object named", f$message)))
  b <- suppressWarnings(tfl_sheets_from_yaml(d))
  expect_true(all(is.na(b$ard$analyses$method[b$ard$analyses$analysis_id %in% c("fit", "est")])))
  ars <- tfl_ars(b$ard)
  ids <- vapply(ars$analyses, function(a) a$id, "")
  expect_false(any(grepl("(^|_)(fit|est)($|_)", ids)))
})

test_that("a figure's code draws the records row its report names, never a fixed df (#1268)", {
  # (cards that say `df`: the code reads the report's records row, recs_x)
  o <- tfl_output("F-1", "figure",
                  data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF"),
                              list(id = "recs_x", from = "ADTTE", subjects_in = "adsl_sub")),
                  content = list(tfl_item("ggplot", list(data = "df", mapping = list(x = "AVAL", y = "TRT01A"))),
                                 tfl_item("geom_point", list()), tfl_item("rtfplot", list())),
                  template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_figure")))
  code <- tfl_content_code(o)
  expect_true(any(grepl("ggplot(data = recs_x,", code, fixed = TRUE)))
  expect_false(any(grepl("\\bdf\\b", code)))
})

test_that("a figure's data rows and object items come back from the sheets as they were written (#1268)", {
  src <- test_path("fixtures", "programs-family", "study", "sample")
  d <- file.path(withr::local_tempdir(), "s")
  dir.create(d)
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  b <- suppressWarnings(tfl_sheets_from_yaml(d))
  to <- file.path(withr::local_tempdir(), "b")
  dir.create(file.path(to, "spec"), recursive = TRUE)
  file.copy(file.path(d, "spec", "series"), file.path(to, "spec"), recursive = TRUE)
  invisible(suppressWarnings(tfl_yaml_from_sheets(b, to)))
  for (id in c("F-14-2-1", "F-14-2-3", "F-14-2-4")) {
    expect_identical(unclass(tfl_read_outputs(to)[[id]])[c("data", "ard")],
                     unclass(tfl_read_outputs(d)[[id]])[c("data", "ard")])
  }
})
