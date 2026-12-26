# Basic normal-path tests of chapter 2 requirements (functional spec, tfl_dev
# spec/tflspec/02-parts-spec.md), named by their IDs.  One check of each
# requirement only; the edges and errors come after the spec settles.  The
# requirements an older test already asserts are mapped to it in
# inst/validation/traceability_matrix.csv.  Fictional data only.

# a copy of the package's sample study (study.yml, defaults.yml, outputs/, series/)
rbi_sample <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  d
}

# a small study (the sample ADSL) whose report T-14-1-1 refers to the study's list SEX
rbi_study <- function(env = parent.frame(), settings = NULL) {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "RBI-1"))
  copy_series_templates(d, series = "tflspec_v1")
  if (length(settings)) {
    sy <- yaml::read_yaml(file.path(d, "study.yml"))
    for (k in names(settings)) sy$settings[k] <- list(settings[[k]])
    yaml::write_yaml(sy, file.path(d, "study.yml"))
  }
  cat(c("codelists:", "  SEX: [{value: F, label: Female}, {value: M, label: Male}]", ""),
      sep = "\n", file = file.path(d, "spec", "defaults.yml"), append = TRUE)
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  file.copy(system.file("extdata", "spec-yaml", "outputs", "T-14-1-1.yml", package = "tflspec"),
            file.path(d, "spec", "outputs"))
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f)
  i <- grep("^codelists:", y)
  j <- grep("^content:", y)
  writeLines(c(y[seq_len(i - 1L)], "codelists:", "  SEX: {list: SEX}", y[j:length(y)]), f)
  d
}


# a study with format sets and a code SPEC report T-1 that gives plan_digits() a set
rbi_digits <- function(set, env = parent.frame()) {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "RBI-2"))
  copy_init_series(d)
  sy <- yaml::read_yaml(file.path(d, "study.yml"))
  sy$settings$format_sets <- set
  yaml::write_yaml(sy, file.path(d, "study.yml"))
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  writeLines(c("id: T-1", "kind: table", "label: Demographics",
               "template: {name: tflspec_v1/page_standard}", "data:", "  - id: adsl_sub",
               "    from: ADSL", "    population: SAF", "analysis:",
               "  - id: BIGN", "    method: categorical", "    data: adsl_sub", "    variables: [TRT01A]",
               "  - id: CONT", "    method: continuous", "    data: adsl_sub", "    by: [TRT01A]",
               "    variables: [AGE]", "    statistics: [N, mean, sd]",
               "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
               "  - plan_cells:", "      continuous:", "        \"n\": \"{N}\"",
               "        Mean (SD): \"{mean} ({sd})\"",
               "  - plan_digits: {continuous: continuous_x}",
               "page:", "  titles:", "    1: {center: Table}"),
             file.path(d, "spec", "outputs", "T-1.yml"))
  d
}

# ---- 2-1 the parts spec's files

test_that("SR0353 tfl_builtin_standards() returns the inputs tflspec carries for a company with none", {
  b <- tfl_builtin_standards()
  expect_named(b, c("about", "setup_code", "code_templates"))
  expect_named(b$setup_code, c("code", "note"))
  expect_true("library(cards)" %in% b$setup_code$code)
  expect_named(b$code_templates, c("name", "code", "note"))
  expect_gt(nrow(b$code_templates), 0L)
})

# ---- 2-2 options and rounding

test_that("SR0360 a template's `rounding` argument is an error: the template has none", {
  d <- rbi_sample()
  st <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  o$template$rounding <- "r"
  expect_error(tfl_resolve_output(o, st), "has no argument rounding")
})

# ---- 2-3 code lists

test_that("SR0370 the generated ARD program makes cl_<variable> from the study's list", {
  d <- rbi_study()
  st <- tfl_read_study_spec(d)
  expect_identical(names(st$codelists$SEX), c("F", "M"))
  code <- tfl_ard_code(st, "T-14-1-1", save = FALSE)
  expect_true('cl_sex <- c("F", "M")' %in% code)
  expect_true(any(grepl("set_levels(SEX = cl_sex)", code, fixed = TRUE)))
})

# ---- 2-4 ARD methods and statistics

test_that("SR0384 the ARD methods, statistics, functions, arguments and model arguments are listed by functions", {
  skip_if_not_installed("cards")
  expect_s3_class(tfl_ard_methods(), "data.frame")
  expect_s3_class(tfl_ard_statistics(), "data.frame")
  expect_s3_class(tfl_ard_functions(), "data.frame")
  expect_s3_class(tfl_ard_args("cards::ard_summary"), "data.frame")
  skip_if_not_installed("survival")
  expect_s3_class(tfl_ard_model_args("survfit", "survival"), "data.frame")
})

test_that("SR0385 tfl_ard_methods() lists the methods an analysis row can name", {
  m <- tfl_ard_methods()
  expect_true(all(c("continuous", "categorical", "km") %in% m$method))
  expect_true(all(c("method", "call", "kind") %in% names(m)))
})

test_that("SR0386 tfl_ard_statistics() lists cards' statistics and tflspec's added ones", {
  s <- tfl_ard_statistics()
  expect_true(all(c("N", "mean", "sd", "median") %in% s$statistic))
  expect_true(all(c("p25", "p75", "geo_mean", "mean_lcl", "mean_ucl") %in% s$statistic))
  expect_true(all(c("statistic", "kind", "group", "fmt") %in% names(s)))
  expect_true(all(tfl_ard_statistics("continuous")$kind == "continuous"))
})

test_that("SR0387 tfl_ard_functions() lists the ARD functions that can be called", {
  skip_if_not_installed("cards")
  f <- tfl_ard_functions()
  expect_true(all(c("cards::ard_summary", "cards::ard_tabulate") %in% f$call))
  expect_true(all(c("call", "label", "shape") %in% names(f)))
})

test_that("SR0388 tfl_ard_args() gives how each argument of an ARD function is filled", {
  skip_if_not_installed("cards")
  a <- tfl_ard_args("cards::ard_summary")
  expect_true(all(c("data", "variables", "by") %in% a$arg))
  expect_true(all(c("arg", "default", "required", "kind", "hint") %in% names(a)))
  expect_true(a$required[a$arg == "variables"])
})

test_that("SR0389 tfl_ard_model_args() gives the arguments of a cardx model's method.args", {
  skip_if_not_installed("survival")
  a <- tfl_ard_model_args("survfit", "survival")
  expect_true(all(c("fn", "arg", "default", "kind", "hint") %in% names(a)))
  expect_true("conf.type" %in% a$arg)
  expect_false(any(c("formula", "data") %in% a$arg))
})

# ---- 2-5 setup code

test_that("SR0403 tfl_setup_values() reads the packages and the time units of a study's setup", {
  v <- tfl_setup_values(list(c("library(cards)", "days_per_month <- 30"), "require(dplyr)"))
  expect_identical(v$attached, c("cards", "dplyr"))
  expect_identical(v$time_units[["days_per_month"]], 30)
  expect_identical(v$time_units[["days_per_week"]], 7)
})

test_that("SR0393 a format set plan_digits() is given with a format that is no count of decimals is an error", {
  skip_on_cran()
  ok <- rbi_digits(list(continuous_x = list(N = 0L, mean = 1L, sd = 2L)))
  expect_no_error(tfl_resolve_output(tfl_read_outputs(ok)[["T-1"]], tfl_read_study_spec(ok)))
  d <- rbi_digits(list(continuous_x = list(N = 0L, mean = "xx.x%", sd = 2L)))
  expect_error(tfl_resolve_output(tfl_read_outputs(d)[["T-1"]], tfl_read_study_spec(d)),
               "which plan_digits[(][)] cannot give")
})
