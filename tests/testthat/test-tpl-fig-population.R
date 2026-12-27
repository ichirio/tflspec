# A2-2 (canon 11-15): a figure's subjects are its report's analysis set,
# written on its data as `population:`.  forest_hr and km_simple take it as
# the argument `population` (as f_km and the table templates), forest_hr's
# default the series' efficacy set, km_simple's required (canon 12-11); the
# report's own set -- its data map
# `data: {population: SAF}`, `common:` until it goes, or a data row of the
# subjects' id -- goes over it.  Fictional data only.

fp_study <- list(settings = list())

fp_report <- function(text) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(text, f)
  .series_read_yaml(f)
}

fp_forest <- function() {
  fp_report(c(
    "id: F-2", "kind: figure", "label: Forest",
    "template:", "  name: tflspec_v1/f_forest_hr", "  ref_group: Drug X", "  param: OS", "  subgroup_vars: [SEX]",
    "  by: TRT01A", "  compare: [Drug X]",
    "  conditions:", "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}"))
}

fp_km <- function() {
  fp_report(c(
    "id: F-1", "kind: figure", "label: Kaplan-Meier",
    "template:", "  name: tflspec_v1/f_km_fn", "  population: FAS", "  param: OS",
    "  by: TRT01A"))
}

fp_subjects_row <- function(o) {
  rows <- o$ard$analysis_data %||% o$data
  Filter(function(r) identical(r$id, "adsl_sub"), rows)[[1L]]
}

test_that("forest_hr and km_simple: the subjects' set is the series' efficacy set by default", {
  for (mk in list(fp_forest, fp_km)) {
    o <- tfl_template_resolve(mk(), study = fp_study)
    expect_identical(fp_subjects_row(o)$population, "FAS")
    expect_identical(attr(o, "args")$population, "FAS")
    expect_identical(.report_set(o), "FAS")
  }
})

test_that("forest_hr and km_simple: the argument population, given as an argument or on the report's data", {
  for (mk in list(fp_forest, fp_km)) {
    # the template's argument (its data step)
    rep <- mk()
    rep$template$population <- "SAF"
    o <- tfl_template_resolve(rep, study = fp_study)
    expect_identical(fp_subjects_row(o)$population, "SAF")
    expect_identical(attr(o, "origins")[["population"]], "report")
    # the canon's place: the report's data map (no rows: no `$` on a value)
    rep <- mk()
    rep$template$population <- NULL  # (km_simple's is required: the data map gives it)
    rep$data <- list(population = "SAF")
    o <- tfl_template_resolve(rep, study = fp_study)
    expect_identical(fp_subjects_row(o)$population, "SAF")
    expect_identical(.report_set(o), "SAF")
    # `common: population` is an old form: the stop names the new place
    e <- expect_error(tfl_output("F-9", "figure", common = list(population = "SAF"),
                                 template = list(name = "tflspec_v1/page_standard+style_figure")),
                      class = "tflspec_old_form")
    expect_match(conditionMessage(e), "tfl_set_report_set()", fixed = TRUE)
  }
})

test_that("forest_hr and km_simple: the report's own set on the subjects' data row goes over it", {
  for (mk in list(fp_forest, fp_km)) {
    rep <- mk()
    rep$data <- list(list(id = "adsl_sub", population = "SAF"))
    o <- tfl_template_resolve(rep, study = fp_study)
    expect_identical(fp_subjects_row(o)$population, "SAF")
  }
})

# 3-13-7 / 3-15-8 (canon 12-07): the records kept, `where` (adtte_sub's,
# after the parameter its row keeps), and the subjects kept besides the
# analysis set, `subject_where` (adsl_sub's); none by default
fp_rows <- function(o) {
  rows <- o$ard$analysis_data %||% o$data
  stats::setNames(rows, vapply(rows, `[[`, "", "id"))
}

test_that("km_simple: the arguments where (adtte_sub) and subject_where (adsl_sub), none by default (SR0807)", {
  r <- fp_rows(tfl_template_resolve(fp_km(), study = fp_study))
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\"")
  expect_s3_class(r$adtte_sub$where, "tfl_r")
  expect_null(r$adsl_sub$where)
  rep <- fp_km()
  rep$template$where <- tfl_r("AVAL > 0")
  rep$template$subject_where <- tfl_r("SEX == \"F\"")
  r <- fp_rows(tfl_template_resolve(rep, study = fp_study))
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\" & AVAL > 0")
  expect_s3_class(r$adtte_sub$where, "tfl_r")
  expect_identical(as.character(r$adsl_sub$where), "SEX == \"F\"")
  # a report's data row of the same id adds to the parameter's condition (SR1379)
  rep <- fp_km()
  rep$data <- list(list(id = "adtte_sub", where = tfl_r("AVAL > 0")))
  r <- fp_rows(tfl_template_resolve(rep, study = fp_study))
  expect_identical(trimws(gsub("\\s+", " ", gsub("# condition of [^\n]*\n", "", as.character(r$adtte_sub$where)))),
                   "PARAMCD == \"OS\" & AVAL > 0")
})

test_that("forest_hr: the arguments where (adtte_sub) and subject_where (adsl_sub), none by default (SR0835)", {
  o <- tfl_template_resolve(fp_forest(), study = fp_study)
  r <- fp_rows(o)
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\"")
  expect_null(r$adsl_sub$where)
  rep <- fp_forest()
  rep$template$where <- tfl_r("AVAL > 0")
  rep$template$subject_where <- tfl_r("AGE >= 65")
  o2 <- tfl_template_resolve(rep, study = fp_study)
  r <- fp_rows(o2)
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\" & AVAL > 0")
  expect_identical(as.character(r$adsl_sub$where), "AGE >= 65")
  # (the HR item's own `where`, its condition rows' param, is not the argument)
  hr <- function(o) Filter(function(a) identical(a$id, "HR"), o$ard$analyses %||% o$analysis$analyses)[[1L]]
  expect_identical(hr(o2)$where, hr(o)$where)
})
