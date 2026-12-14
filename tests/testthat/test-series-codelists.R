# A series' code lists (PS-12, K1-K6): series.yml's `codelists:`, in
# defaults.yml's form, read by a study under its own lists: the study's
# name wins whole, the others come from its series copies, two copies that
# differ are an error of the check and a warning on read.  Fictional
# series only.

cl_study <- function(defaults = character(), series = list(), env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 2", "study_id: CL-1"), file.path(d, "study.yml"))
  writeLines(c("codelists:", defaults), file.path(d, "spec", "defaults.yml"))
  for (s in names(series)) {
    dir.create(file.path(d, "spec", "series", s), recursive = TRUE)
    writeLines(c(paste0("name: ", s), "values: {}", "codelists:", series[[s]]),
               file.path(d, "spec", "series", s, "series.yml"))
  }
  d
}

sex_fm <- c("  SEX:", "    - {value: F, label: Female}", "    - {value: M, label: Male}")
sex_wm <- c("  SEX:", "    - {value: F, label: Women}", "    - {value: M, label: Men}")
race <- c("  RACE:", "    - {value: WHITE, label: White}", "    - {value: ASIAN, label: Asian}")

test_that("a study takes the lists only its series have; its own name wins whole", {
  d <- cl_study(defaults = sex_wm[1:2], series = list(a_v1 = c(sex_fm, race)))
  st <- tfl_read_study_spec(d)
  # (the study's SEX, whole: its one row, not the series' two)
  expect_identical(st$codelists$SEX, c(F = "Women"))
  expect_identical(st$codelists$RACE, c(WHITE = "White", ASIAN = "Asian"))
  expect_null(attr(st$codelists, "problems"))
})

test_that("a study with no lists of its own reads the series'", {
  d <- cl_study(defaults = "  {}", series = list(a_v1 = sex_fm))
  writeLines("codelists: {}", file.path(d, "spec", "defaults.yml"))
  st <- tfl_read_study_spec(d)
  expect_identical(st$codelists$SEX, c(F = "Female", M = "Male"))
})

test_that("two copies with the same name: the same list is fine; different lists warn and are an error of the check", {
  d <- cl_study(defaults = race, series = list(a_v1 = sex_fm, b_v1 = sex_fm))
  expect_silent(st <- tfl_read_study_spec(d))
  expect_identical(st$codelists$SEX, c(F = "Female", M = "Male"))

  d <- cl_study(defaults = race, series = list(a_v1 = sex_fm, b_v1 = sex_wm))
  expect_warning(st <- tfl_read_study_spec(d), "code list SEX: series a_v1 and series b_v1 each have it")
  expect_identical(st$codelists$SEX, c(F = "Female", M = "Male"))
  p <- attr(st$codelists, "problems")
  expect_identical(p$level, "error")
  expect_identical(p$source, "series b_v1")
  ck <- suppressWarnings(tfl_check_spec(d))
  hit <- ck[grepl("^codelists: SEX", ck$item), ]
  expect_identical(hit$level, "error")
  expect_match(hit$item, "(series b_v1)", fixed = TRUE)

  # the study settles it by writing the name
  d <- cl_study(defaults = sex_fm, series = list(a_v1 = sex_fm, b_v1 = sex_wm))
  expect_silent(st <- tfl_read_study_spec(d))
  expect_null(attr(st$codelists, "problems"))
})

test_that("a series' list read with the study's rules: its problems say the series", {
  d <- cl_study(defaults = race,
                series = list(a_v1 = c("  SEX:", "    - {value: F, label: Female}",
                                       "    - {value: F, label: Woman}")))
  st <- tfl_read_study_spec(d)
  p <- attr(st$codelists, "problems")
  expect_identical(p$source, "series a_v1")
  expect_identical(p$level, "error")
  expect_match(p$message, "in it 2 times")
  # a map of codes to labels is not a list: a problem, the study still opens
  d <- cl_study(defaults = race, series = list(a_v1 = c("  SEX: {F: Female, M: Male}")))
  st <- tfl_read_study_spec(d)
  p <- attr(st$codelists, "problems")
  expect_identical(p$source, "series a_v1")
  expect_match(p$message, "series a_v1: series.yml `codelists:`")
  expect_null(st$codelists$SEX)
})

test_that("tflspec_v1 carries SAMPLE-01's lists in defaults.yml's form", {
  y <- yaml::read_yaml(file.path(tfl_series_dir("tflspec_v1"), "series.yml"))
  expect_identical(names(y$codelists), c("SEX", "AGEGR1", "RACE", "ETHNIC"))
  cl <- tflspec:::.study_codelists_read(y$codelists)
  expect_null(attr(cl, "problems"))
  expect_identical(cl$SEX, c(F = "Female", M = "Male"))
  expect_identical(names(cl$AGEGR1), c("<65", ">=65"))
})
