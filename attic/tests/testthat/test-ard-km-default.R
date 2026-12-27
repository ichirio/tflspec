# Moved out of tests/testthat/test-ard-km-default.R (attic).

test_that("tfl_tpl km: conf_type given is the given; not given is the catalog's default", {
  fit_code <- function(...) {
    e <- tfl_template_expand("km", list(param = "PFS", by = "TRT01A", ...))
    st <- Filter(function(s) identical(s$step, "survfit"), e$data$steps)[[1L]]
    paste(.fig_stats_code(list(st), src = "df")$code, collapse = "\n")
  }
  expect_match(fit_code(), "survfit2(Surv(AVAL, CNSR == 0) ~ TRT01A, data = df, conf.type = \"log-log\")", fixed = TRUE)
  expect_match(fit_code(conf_type = "plain"), "conf.type = \"plain\"", fixed = TRUE)
  expect_false(grepl("conf.type", fit_code(conf_type = "log"), fixed = TRUE))
  expect_match(fit_code(conf_type = "log-log"), "conf.type = \"log-log\"", fixed = TRUE)
  withr::local_options(tflspec.ard_methods = km_catalog("method.args = list(conf.type = \"plain\")"))
  expect_match(fit_code(), "conf.type = \"plain\"", fixed = TRUE)
  expect_match(fit_code(conf_type = "log-log"), "conf.type = \"log-log\"", fixed = TRUE)
  withr::local_options(tflspec.ard_methods = km_catalog(""))
  expect_false(grepl("conf.type", fit_code(), fixed = TRUE))
})
