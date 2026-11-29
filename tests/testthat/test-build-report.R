# tfl_build_report(): a report made in the session from its SPEC and data in
# memory, with no study folder and no home (PRINCIPLES 1.43, tflspec#1047
# step 2).  The study (helper-template-run.R's tsr_study()) is only the
# reference: what tfl_run_output() makes from its files.

br_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# the bundled data's study (helper-template-run.R), its series templates copied
br_study <- function() {
  d <- tsr_study(withr::local_tempdir(.local_envir = parent.frame()))
  for (t in c("tflspec_summary", "tflspec_listing")) tfl_copy_templates(d, paste0("tflspec_v1/", t))
  d
}

br_data <- function(d) {
  rd <- function(x) haven::read_xpt(file.path(d, "adam", paste0(x, ".xpt")))
  list(ADSL = rd("adsl"), adae = rd("adae"), ADTTE = rd("adtte"))
}

br_summary <- function(...) {
  tfl_output("T-DM", "table", label = "Demographics", common = list(population = "SAF"),
             extends = "defaults",
             template = list(name = "tflspec_v1/tflspec_summary",
                             args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX", ...)))
}

# (the run's date and time, wherever a footer prints them, are not the report)
br_rtf <- function(f) {
  x <- readLines(f, warn = FALSE)
  x <- gsub("[0-9]{4}-[0-9]{2}-[0-9]{2}([T ][0-9]{2}:[0-9]{2}(:[0-9]{2})?)?", "<date>", x)
  gsub("[0-9]{2}[A-Z][a-z]{2}[0-9]{4} +[0-9]{2}:[0-9]{2}", "<date>", x)
}

test_that("with the study: the RTF tfl_run_output() makes from the study's files, from data in memory", {
  br_skip()
  d <- br_study()
  tfl_write_output(br_summary(), file.path(d, "spec", "outputs", "T-DM.yml"))
  a <- suppressWarnings(suppressMessages(tfl_run_output("T-DM", dir = d)))
  st <- tfl_read_study_spec(d)
  data <- br_data(d)
  # (the study's files are not read: its data moved away)
  unlink(file.path(d, "adam"), recursive = TRUE)
  f <- file.path(withr::local_tempdir(), "out", "t-dm.rtf")
  b <- suppressWarnings(suppressMessages(
    tfl_build_report(file.path(d, "spec", "outputs", "T-DM.yml"), data, study = st, file = f)))
  expect_identical(b, normalizePath(f, winslash = "/"))
  expect_identical(br_rtf(b), br_rtf(a))
})

test_that("a figure content (km_simple's km_curves): its analysis data made, in the study and in memory", {
  br_skip()
  skip_if_not_installed("survival")
  skip_if_not_installed("ggplot2")
  d <- br_study()
  tfl_copy_templates(d, "tflspec_v1/km_simple")
  o <- tfl_output("F-KM", "figure", label = "KM", common = list(population = "SAF"), extends = "defaults",
                  template = list(name = "tflspec_v1/km_simple", args = list(by = "TRT01A")))
  tfl_write_output(o, file.path(d, "spec", "outputs", "F-KM.yml"))
  # (the report's data rows, adsl_sub and adtte_sub, made as its program makes them)
  f <- suppressWarnings(suppressMessages(tfl_run_output("F-KM", dir = d)))
  expect_true(file.exists(f))
  st <- tfl_read_study_spec(d)
  g <- suppressWarnings(suppressMessages(tfl_build_report(o, br_data(d), study = st)))
  expect_s3_class(g, "ggplot")
  expect_error(suppressWarnings(tfl_build_report(o, br_data(d)["ADSL"], study = st)),
               "reads ADTTE, which `data` has not got (it has ADSL)", fixed = TRUE)
})

test_that("with no study: nothing written, no home read; an analysis set stops, naming the key", {
  br_skip()
  d <- br_study()
  data <- br_data(d)
  # a home whose series would break the build if it were read
  home <- withr::local_tempdir()
  bad <- file.path(home, "tflplanner", "standards", "series", "tflspec_v1")
  dir.create(bad, recursive = TRUE)
  writeLines(c("name: tflspec_v1", "label: [not, closed"), file.path(bad, "series.yml"))
  withr::local_envvar(R_USER_DATA_DIR = home, R_USER_CONFIG_DIR = home, R_USER_CACHE_DIR = home)
  withr::local_options(tflspec.series_dir = NULL, tflspec.series_packages = NULL,
                       tflspec.ai_home = NULL, tflplanner.home = NULL)
  before <- list.files(home, recursive = TRUE, all.files = TRUE)
  wd <- withr::local_tempdir()
  withr::local_dir(wd)
  # the template's analysis set (its default, the series' SAF) is the study's
  expect_error(tfl_build_report(br_summary(), data),
               "T-DM: the analysis set SAF (template: args: population) is the study's", fixed = TRUE)
  # its subjects given as the data, the set unset: the table
  o <- br_summary(population = tfl_unset())
  o$common$population <- NULL
  saf <- data
  saf$ADSL <- saf$ADSL[saf$ADSL$SAFFL == "Y", ]
  p <- suppressWarnings(suppressMessages(tfl_build_report(o, saf)))
  expect_s3_class(p, "table_plan")
  expect_true(is.data.frame(attr(p, "ard")))
  expect_identical(list.files(wd, recursive = TRUE, all.files = TRUE), character())
  expect_identical(list.files(home, recursive = TRUE, all.files = TRUE), before)
})

test_that("tfl_build_report(): a dataset `data` has not got, and what its arguments must be", {
  br_skip()
  d <- br_study()
  st <- tfl_read_study_spec(d)
  data <- br_data(d)
  o <- tfl_output("L-AE", "listing", label = "AEs", common = list(population = "SAF"), extends = "defaults",
                  template = list(name = "tflspec_v1/tflspec_listing",
                                  args = list(from = "ADAE", columns = list(list(vars = "AEDECOD", label = "Preferred term")))))
  expect_error(suppressWarnings(tfl_build_report(o, data["ADSL"], study = st)),
               "reads ADAE, which `data` has not got (it has ADSL)", fixed = TRUE)
  expect_error(tfl_build_report(list(id = "x"), data), "`spec` is a report")
  expect_error(tfl_build_report(o, data$ADSL), "`data` is a named list of data frames")
  expect_error(tfl_build_report(o, list(adsl = data$ADSL, ADSL = data$ADSL)), "`data` names ADSL twice")
  expect_error(tfl_build_report(o, data, study = d), "`study` is NULL or a study's spec")
  expect_error(tfl_build_report(o, data, file = c("a", "b")), "`file` is NULL or one path")
})
