# Basic normal-path tests for a few requirements of the functional spec.
# Fictional values only.

rbc_study <- function() {
  tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
}

rbc_demog <- function(args = list()) {
  tfl_output("T-9", "table", common = list(population = "SAF"),
             template = list(name = "demog",
                             args = utils::modifyList(list(by = "TRT01A", continuous = "AGE"), args)))
}

test_that("3-3-3 tfl_template_routes() says where each argument's value comes from", {
  r <- tfl_template_routes(rbc_demog(), rbc_study())
  expect_s3_class(r, "data.frame")
  expect_true(all(c("param", "value", "route") %in% names(r)))
  # the report SPEC's own values are "own"; one it does not give comes from the template
  expect_identical(r$route[r$param == "by"], "own")
  expect_identical(r$route[r$param == "continuous"], "own")
  expect_identical(r$route[r$param == "total"], "template")
  # a study-standard route says its key
  expect_true(any(startsWith(r$route, "study:")))
})

test_that("2-12-11 km_1 exposes to a report only the arguments its template file names", {
  y <- tflspec:::.series_read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "km_1.yml"))
  d <- tfl_arg_defs(template = "tflspec_v1/km_1")
  expect_setequal(d$name, names(y$params))
  # the arguments that decide the figure's purpose
  expect_true(all(c("by", "param", "population", "time_unit") %in% d$name))
  # the cards' own arguments are not exposed (a card is not a parameter)
  expect_false(any(c("ggsurvfit", "rtfplot", "add_risktable") %in% d$name))
  expect_identical(y$extends, "standard_figure")
})

test_that("2-13-8 !unset in a report's page: removes a line of the style's header", {
  u <- tfl_unset()
  # the style's header: two lines
  cfg <- list(header = list(first = list(`1` = list(left = "Sponsor"), `2` = list(left = "Study"))))
  pg <- tflspec:::.page_resolve(cfg, NULL, tflspec:::.page_over(NULL, list(header = list(first = list(`1` = u)))))
  expect_identical(pg$header, list(`1` = list(left = "Study")))
  # a report that says nothing keeps both lines
  pg <- tflspec:::.page_resolve(cfg, NULL, tflspec:::.page_over(NULL, NULL))
  expect_identical(names(pg$header), c("1", "2"))
})

test_that("2-14-5 tfl_param() builds a template argument definition with the fields given", {
  p <- tfl_param("population", "SAF", doc = "the analysis set", type = "text",
                 required = FALSE, tier = "usual")
  expect_s3_class(p, "tfl_param")
  expect_identical(p$name, "population")
  expect_identical(p$default, "SAF")
  expect_identical(p$doc, "the analysis set")
  expect_identical(p$type, "text")
  expect_identical(p$tier, "usual")
  expect_false(p$required)
})

test_that("3-3-6-2 tfl_template_to_spec() writes a removed argument as !unset", {
  root <- withr::local_tempdir("rbc")
  st <- file.path(root, "STUDY-RBC")
  dir.create(st)
  writeLines(c("spec_version: 2", "study_id: STUDY-RBC"), file.path(st, "study.yml"))
  copy_series_templates(st, series = "tflspec_v1")
  f <- file.path(root, "T-1.yml")
  # the template's col_header argument removed: the style's header card goes
  writeLines(c("id: T-RBC-1", "kind: table", "label: Fictional demographics",
               "template:", "  name: tflspec_v1/tflspec_summary", "  by: TRT01A",
               "  continuous: [AGE]", "  categorical: [SEX]", "  col_header: !unset"), f)
  b <- tfl_template_to_spec(tfl_read_output(f), tfl_read_study_spec(st))
  g <- file.path(root, "B.yml")
  tfl_write_output(b, g)
  txt <- readLines(g, encoding = "UTF-8", warn = FALSE)
  expect_true(any(grepl("plan_col_header: !unset", txt, fixed = TRUE)))
})
