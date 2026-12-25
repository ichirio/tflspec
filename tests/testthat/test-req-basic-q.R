# Basic normal-path tests of requirements that had no test named by their IDs
# (functional spec): SR1249 (6-4), SR1287 and SR1291 (5-5).  One check of each
# requirement; the edges and errors come after the spec settles.  Fictional
# data only.

rbq_report <- function() {
  tfl_output("T-1", "table", template = list(name = "tflspec_v1/t_summary", population = "SAF",
                                              by = "TRT01A", continuous = "AGE"))
}

test_that("SR1249 tfl_content_run() on a report whose template is not applied stops and says to use tfl_resolve_output() first", {
  expect_error(tfl_content_run(rbq_report(), list(), study = NULL), "not applied yet.*tfl_resolve_output")
})

test_that("SR1287 a report's template arguments are written in full or minimal, as chosen", {
  o <- rbq_report()
  full <- tfl_report_params(o, params = "full")
  min <- tfl_report_params(o, params = "minimal")
  expect_gt(length(full$template$args), length(min$template$args))
  expect_true(all(names(min$template$args) %in% names(full$template$args)))
  # the arguments the report sets and the required ones are in both
  expect_true(all(c("population", "by", "continuous") %in% names(min$template$args)))
  # (a default is written in full, and not in minimal)
  expect_true("missing_row" %in% names(full$template$args))
  expect_false("missing_row" %in% names(min$template$args))
})

test_that("SR1291 a report converts between full and minimal: the same report, no sample values, only default values taken out, the source dataset kept", {
  o <- rbq_report()
  full <- tfl_report_params(o, params = "full")
  min <- tfl_report_params(full, params = "minimal")
  back <- tfl_report_params(min, params = "full")
  made <- function(x) {
    r <- tfl_template_resolve(x, study = list(settings = list()))
    attr(r, "origins") <- NULL
    r
  }
  expect_identical(made(full), made(o))
  expect_identical(made(min), made(o))
  expect_identical(made(back), made(o))
  # no sample values: the arguments the report did not give have none written
  expect_null(full$template$args$categorical)
  # the default-equal values are taken out, but the source dataset stays
  expect_false("missing_row" %in% names(min$template$args))
  expect_identical(min$template$args$from, "ADSL")
})
