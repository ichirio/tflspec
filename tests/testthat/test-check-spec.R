# tfl_check_spec(): the ARD definition, each report's content and a figure's
# design against the installed packages, in one table

cs_study <- function() {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "CS-1")
  # (its copy of the series, until the AI's study init copies one: plan 22.5)
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  d
}

test_that("SR0259 SR0409 SR0410 SR0411 an argument cards does not have, a function it does not have, an item rtfreporter does not take", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- cs_study()
  an <- function(id, method, args = NULL) Filter(Negate(is.null), list(
    id = id, method = method, data = "adsl_sub", by = "TRT01A", variables = "AGE", args = args))
  o <- tfl_set_report_set(tfl_output("T-AGE", "table", label = "Age",
    ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
               analyses = list(an("AGE", "cards::ard_summary", "nope = 1"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A", nope = 2))), template = list(name = "tflspec_v1/page_standard+style_table")), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  p <- tfl_check_spec(d, "T-AGE")
  w <- p[p$part == "ard", ]
  # (SR0259, K21: a warning, not a note)
  expect_true(any(w$output_id == "T-AGE" & w$item == "AGE" & w$level == "warning" &
                    grepl("has no argument `nope`", w$message)))
  expect_true(any(p$part == "content" & p$item == "table_plan(nope)"))
  # a function cards does not have: an error of the ARD definition
  o$ard$analyses <- list(an("AGE", "cards::ard_nonexistent"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  p2 <- tfl_check_spec(d, "T-AGE")
  expect_true(any(p2$part == "ard" & p2$level == "error" & grepl("has no ard_nonexistent", p2$message)))
  expect_error(tfl_check_spec(d, "T-NONE"), "no report")
  # SR0410: one row a problem, in the table's columns; SR0411: the packages' versions
  expect_identical(names(p), c("output_id", "part", "item", "level", "message", "settled_by"))
  expect_true(all(p$level %in% c("error", "warning", "note", "check")))
  v <- attr(p, "versions")
  expect_identical(names(v), c("package", "installed"))
  expect_true(all(c("tflspec", "cards") %in% v$package))
  expect_identical(v$installed[v$package == "tflspec"], as.character(utils::packageVersion("tflspec")))
})

test_that("an analysis item that is not a map: one error row for the report, not a silent drop (#1000)", {
  skip_if_not_installed("haven")
  d <- cs_study()
  o <- tfl_set_report_set(tfl_output("T-AGE", "table", label = "Age",
    ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
               analyses = list(list(id = "AGE", method = "continuous", data = "adsl_sub", by = "TRT01A",
                                    variables = "AGE"), "not a map")),
    content = list(tfl_item("table_plan", list(cols = "TRT01A"))), template = list(name = "tflspec_v1/page_standard+style_table")), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  p <- tfl_check_spec(d, "T-AGE")
  # (the file's `analysis:` is a list of maps, SR0120: its reader stops, one row)
  r <- p[p$output_id %in% "T-AGE" & p$level == "error", ]
  expect_identical(nrow(r), 1L)
  expect_identical(r$part, "file")
  expect_match(r$message, "the list of the report's analyses, each a map", fixed = TRUE)
  # (not R's own error from a check that walks the items after it)
  expect_false(any(grepl("$ operator", p$message, fixed = TRUE)))
})

test_that("SR0412 build = TRUE lays the report out as tfl_run_output() does: a plan item that stops its RTF is an error (#1052)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- cs_study()
  # a plan_digits() keyed by a column the table has not got: the plan is
  # made, its RTF stops (a table's plan items run only when it is laid out)
  o <- tfl_output("T-AGE", "table", label = "Age",
                  template = list(name = "tflspec_v1/t_summary",
                                  args = list(population = "SAF", by = "TRT01A", continuous = "AGE")),
                  content = list(tfl_item("plan_digits", list(PARAM = 1))))
  invisible(copy_series_templates(d, "tflspec_v1/t_summary"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  run <- tryCatch(suppressWarnings(tfl_run_output("T-AGE", dir = d)), error = function(e) e)
  expect_s3_class(run, "error")
  expect_match(conditionMessage(run), "plan_digits() names 'PARAM'", fixed = TRUE)
  b <- suppressWarnings(check_build(d, output_id = "T-AGE"))
  expect_identical(b$output_id, "T-AGE")
  expect_identical(b$level, "error")
  expect_match(b$message, "the report cannot be made: the RTF: plan_digits() names 'PARAM'", fixed = TRUE)
  p <- suppressWarnings(tfl_check_spec(d, "T-AGE", build = TRUE))
  expect_identical(tfl_check_reports(p)$level, "ERROR")
  # nothing written to the study: no RTF left there
  expect_identical(list.files(d, "[.]rtf$", recursive = TRUE), character())
  # (nor left in the session's temporary folder)
  expect_identical(list.files(tempdir(), "^check-build"), character())
  # the same report without the item: OK, as its RTF is made
  o$content <- NULL
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  expect_identical(nrow(suppressWarnings(check_build(d, output_id = "T-AGE"))), 0L)
  expect_true(file.exists(suppressWarnings(tfl_run_output("T-AGE", dir = d))))
})

test_that("SR0420 a report with no template, a report with old keys (extends, style, last_step): a row each, the others checked (plan 23 P1)", {
  skip_if_not_installed("haven")
  d <- cs_study()
  out <- file.path(d, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  writeLines(c("id: T-NT", "kind: table", "content: []"), file.path(out, "T-NT.yml"))
  writeLines(c("id: T-OLD", "kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "extends: [defaults]", "style: small_table", "last_step: page"), file.path(out, "T-OLD.yml"))
  p <- tfl_check_spec(d)
  # (no template: the report's one row, of its template)
  r <- p[p$output_id %in% "T-NT", ]
  expect_identical(nrow(r), 1L)
  expect_identical(c(r$part, r$item, r$level), c("template", "template", "error"))
  expect_match(r$message, "report T-NT names no template", fixed = TRUE)
  expect_match(r$message, "style_table", fixed = TRUE)
  # (an old key: a row a key, its file's, saying what to write instead)
  r <- p[p$output_id %in% "T-OLD", ]
  for (k in c("extends", "style", "last_step")) {
    hit <- r[endsWith(r$item, paste0(": ", k)), ]
    expect_identical(nrow(hit), 1L, info = k)
    expect_identical(c(hit$part, hit$level), c("file", "error"), info = k)
    expect_match(hit$message, "is no longer read", fixed = TRUE, info = k)
  }
})

test_that("function check by package: a figure's ggsurvfit, ggplot2 and tflspec functions are not asked of rtfreporter", {
  skip_if_not_installed("haven")
  d <- cs_study()
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_output("F-KM", "figure", label = "KM",
                  template = list(name = "tflspec_v1/f_km", by = "TRT01A", population = "SAF"),
                  content = list(tfl_item("add_censor_mark", list()),
                                 tfl_item("scale_x_continuous", list(name = "Days")),
                                 tfl_item("theme_tfl", list()),
                                 tfl_item("scale_colour_tfl", list())))
  tfl_write_output(o, file.path(d, "spec", "outputs", "F-KM.yml"))
  p <- tfl_check_spec(d, "F-KM")
  expect_false(any(grepl("update rtfreporter", p$message, fixed = TRUE)))
})

test_that("SR0259 the Check says a name a function does not have and a value of the wrong kind at warning, other findings of the read at note", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  d <- cs_study()
  an <- function(id, method, args) list(id = id, method = method, data = "adsl_sub", by = "TRT01A",
                                       variables = "AGE", args = args)
  check <- function(...) {
    o <- tfl_set_report_set(tfl_output("T-AGE", "table", label = "Age",
      ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
                 analyses = list(...)),
      content = list(tfl_item("table_plan", list(cols = "TRT01A"))),
      template = list(name = "tflspec_v1/page_standard+style_table")), "SAF")
    tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
    p <- tfl_check_spec(d, "T-AGE")
    p[p$part == "ard", ]
  }
  # a name the function has not (a typo that cardx passes on and drops: a wrong number, quietly)
  w <- check(an("AGE", "cardx::ard_stats_t_test", "var.eqaul = TRUE"))
  expect_true(any(w$level == "warning" & grepl("has no argument `var.eqaul`", w$message)))
  # a value of the wrong kind (the run keeps an error in the ARD and shows no p-value)
  w <- check(an("AGE", "cardx::ard_stats_t_test", "var.equal = \"yes\""))
  expect_true(any(w$level == "warning" & grepl("var.equal", w$message)))
  expect_false(any(w$level == "note" & grepl("var.equal", w$message)))
})
