# tfl_check_spec(): the ARD definition, each report's content and a figure's
# design against the installed packages, in one table

cs_study <- function() {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  tfl_ai_study_init(d, adam = "adam", study_id = "CS-1")
  # (its copy of the series, until the AI's study init copies one: plan 22.5)
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  d
}

test_that("a clean report: no rows; the versions come with it", {
  skip_if_not_installed("haven")
  d <- cs_study()
  tfl_write_output(tfl_output("T-DM", "table", common = list(population = "SAF"),
                              template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX"))),
                   file.path(d, "spec", "outputs", "T-DM.yml"))
  p <- tfl_check_spec(d)
  expect_named(p, c("output_id", "part", "item", "level", "message"))
  expect_identical(nrow(p[p$level == "error", ]), 0L)
  v <- attr(p, "versions")
  expect_identical(v$package, c("tflspec", "rtfreporter", "cards", "cardx", "ggplot2"))
  expect_identical(v$installed[1L], format(utils::packageVersion("tflspec")))
})

test_that("an argument cards does not have, a function it does not have, an item rtfreporter does not take", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- cs_study()
  an <- function(id, method, args = NULL) Filter(Negate(is.null), list(
    id = id, method = method, data = "adsl_sub", by = "TRT01A", variables = "AGE", args = args))
  o <- tfl_output("T-AGE", "table", common = list(population = "SAF"), label = "Age",
    ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
               analyses = list(an("AGE", "cards::ard_summary", "nope = 1"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A", nope = 2))), template = list(name = "tflspec_v1/standard_letter+standard_table_style"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  p <- tfl_check_spec(d, "T-AGE")
  w <- p[p$part == "ard", ]
  expect_true(any(w$output_id == "T-AGE" & w$item == "AGE" & w$level == "note" &
                    grepl("has no argument `nope`", w$message)))
  expect_true(any(p$part == "content" & p$item == "table_plan(nope)"))
  # a function cards does not have: an error of the ARD definition
  o$ard$analyses <- list(an("AGE", "cards::ard_nonexistent"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  p2 <- tfl_check_spec(d, "T-AGE")
  expect_true(any(p2$part == "ard" & p2$level == "error" & grepl("has no ard_nonexistent", p2$message)))
  expect_error(tfl_check_spec(d, "T-NONE"), "no report")
})

test_that("an analysis item that is not a map: one error row for the report, not a silent drop (#1000)", {
  skip_if_not_installed("haven")
  d <- cs_study()
  o <- tfl_output("T-AGE", "table", common = list(population = "SAF"), label = "Age",
    ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
               analyses = list(list(id = "AGE", method = "continuous", data = "adsl_sub", by = "TRT01A",
                                    variables = "AGE"), "not a map")),
    content = list(tfl_item("table_plan", list(cols = "TRT01A"))), template = list(name = "tflspec_v1/standard_letter+standard_table_style"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  p <- tfl_check_spec(d, "T-AGE")
  r <- p[p$item == "analysis item 2", ]
  expect_identical(nrow(r), 1L)
  expect_identical(c(r$output_id, r$part, r$level), c("T-AGE", "analysis", "error"))
  expect_match(r$message, "^analysis item 2 of T-AGE is not a map \\(it is `not a map`\\)")
  # (not R's own error from a check that walks the items after it)
  expect_false(any(grepl("$ operator", p$message, fixed = TRUE)))
})

test_that("build = TRUE: a report the checks pass is built; one that cannot be made has a build error row (#519)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("ggsurvfit")
  d <- cs_study()
  tfl_write_output(tfl_output("T-DM", "table", common = list(population = "SAF"),
                              template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX"))),
                   file.path(d, "spec", "outputs", "T-DM.yml"))
  # a KM of ADTTE, which the study does not have: read, it cannot be made
  tfl_write_output(tfl_output("F-KM", "figure", common = list(population = "SAF"),
                              template = list(name = "km", args = km_survival_args(by = "TRT01A")),
                              data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                                       list(step = "param", value = "PFS")))),
                   file.path(d, "spec", "outputs", "F-KM.yml"))
  p0 <- suppressWarnings(tfl_check_spec(d))
  expect_false("build" %in% p0$part)
  p <- suppressWarnings(tfl_check_spec(d, build = TRUE))
  b <- p[p$part == "build", ]
  expect_identical(b$output_id, "F-KM")
  expect_identical(b$level, "error")
  expect_match(b$message, "the report cannot be made: ", fixed = TRUE)
  expect_false(any(p$output_id %in% "T-DM" & p$level == "error"))
  r <- tfl_check_reports(p)
  expect_identical(r$level[r$output_id == "T-DM"], "OK")
  expect_identical(r$level[r$output_id == "F-KM"], "ERROR")
  expect_true("F-KM" %in% names(tfl_check_fix_text(p)))
  # on its own
  b2 <- suppressWarnings(tfl_check_build(d))
  expect_identical(b2$output_id, "F-KM")
  expect_identical(attr(b2, "ids"), c("F-KM", "T-DM"))
  expect_identical(nrow(suppressWarnings(tfl_check_build(d, output_id = "T-DM"))), 0L)
  expect_error(tfl_check_build(d, output_id = "NOPE"), "no report")
})

test_that("build = TRUE lays the report out as tfl_run_output() does: a plan item that stops its RTF is an error (#1052)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- cs_study()
  # a plan_digits() keyed by a column the table has not got: the plan is
  # made, its RTF stops (a table's plan items run only when it is laid out)
  o <- tfl_output("T-AGE", "table", label = "Age",
                  template = list(name = "tflspec_v1/tflspec_summary",
                                  args = list(population = "SAF", by = "TRT01A", continuous = "AGE")),
                  content = list(tfl_item("plan_digits", list(PARAM = 1))))
  invisible(copy_series_templates(d, "tflspec_v1/tflspec_summary"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-AGE.yml"))
  run <- tryCatch(suppressWarnings(tfl_run_output("T-AGE", dir = d)), error = function(e) e)
  expect_s3_class(run, "error")
  expect_match(conditionMessage(run), "plan_digits() names 'PARAM'", fixed = TRUE)
  b <- suppressWarnings(tfl_check_build(d, output_id = "T-AGE"))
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
  expect_identical(nrow(suppressWarnings(tfl_check_build(d, output_id = "T-AGE"))), 0L)
  expect_true(file.exists(suppressWarnings(tfl_run_output("T-AGE", dir = d))))
})

test_that("page: titles under a study header that prints the label, title and population: a warning (#518)", {
  skip_if_not_installed("haven")
  d <- cs_study()
  # (the package's standard page as the study's: its header prints them)
  file.copy(file.path(tfl_series_dir("tflspec_v1"), "templates", "standard_letter.yml"),
            file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates"), overwrite = TRUE)
  # (the series' style standard's header prints the label, title and population;
  # `tflspec_v1/standard`: the study has a set `standard` of its own)
  o <- tfl_output("T-DM", "table", common = list(population = "SAF"), label = "Demographics",
                  template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX")),
                  page = list(titles = list("1" = list(center = "Table 14.1.1"),
                                            "2" = list(center = "Demographics"))))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-DM.yml"))
  p <- tfl_check_spec(d)
  w <- p[p$part == "page", ]
  expect_identical(nrow(w), 1L)
  expect_identical(w$level, "warning")
  expect_match(w$message, "{OUTPUT_LABEL}, {OUTPUT_TITLE}, {OUTPUT_POPULATION}", fixed = TRUE)
  expect_match(w$message, "Remove `page: titles`", fixed = TRUE)
  # the report's own tokens fill the header: its label, its analysis set's label
  st <- tfl_read_study_spec(d)
  tk <- tfl_report_tokens(o, study = st)
  expect_identical(unname(tk["OUTPUT_TITLE"]), "Demographics")
  expect_identical(unname(tk["OUTPUT_POPULATION"]), "Safety Population")
  # without its titles: no warning
  o$page <- NULL
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-DM.yml"))
  expect_false("page" %in% tfl_check_spec(d)$part)
  # the agent's instructions say so (the study's page, its copied series'
  # style `standard`, prints them)
  s <- tflspec:::.ai_spec_settings(d)
  expect_identical(s$titles_in_header, c("OUTPUT_LABEL", "OUTPUT_TITLE", "OUTPUT_POPULATION"))
  expect_match(tflspec:::.ai_titles_text(s$titles_in_header), "no `page: titles`", fixed = TRUE)
  expect_match(tflspec:::.ai_titles_text(character()), "`page: titles`, from the shell", fixed = TRUE)
  expect_match(tflspec:::.ai_titles_text(character()), "the TOC's title only when none", fixed = TRUE)
  # a line the general conventions ask of every output is written when a shell leaves it out (#960)
  expect_match(tflspec:::.ai_titles_text(character()), "general conventions ask of every output", fixed = TRUE)
})

test_that("a report with no template, a report with old keys (extends, style, last_step): a row each, the others checked (plan 23 P1)", {
  skip_if_not_installed("haven")
  d <- cs_study()
  out <- file.path(d, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  writeLines(c("id: T-NT", "kind: table", "content: []"), file.path(out, "T-NT.yml"))
  writeLines(c("id: T-OLD", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
               "extends: [defaults]", "style: small_table", "last_step: page"), file.path(out, "T-OLD.yml"))
  p <- tfl_check_spec(d)
  # (no template: the report's one row, of its template)
  r <- p[p$output_id %in% "T-NT", ]
  expect_identical(nrow(r), 1L)
  expect_identical(c(r$part, r$item, r$level), c("template", "template", "error"))
  expect_match(r$message, "report T-NT names no template", fixed = TRUE)
  expect_match(r$message, "standard_table", fixed = TRUE)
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
  o <- tfl_output("F-KM", "figure", label = "KM", data = list(population = "SAF"),
                  template = list(name = "tflspec_v1/km_1", by = "TRT01A"),
                  content = list(tfl_item("add_censor_mark", list()),
                                 tfl_item("scale_x_continuous", list(name = "Days")),
                                 tfl_item("theme_tfl", list()),
                                 tfl_item("scale_colour_tfl", list())))
  tfl_write_output(o, file.path(d, "spec", "outputs", "F-KM.yml"))
  p <- tfl_check_spec(d, "F-KM")
  expect_false(any(grepl("update rtfreporter", p$message, fixed = TRUE)))
})
