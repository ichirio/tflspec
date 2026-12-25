# Arguments the template's purpose does not fix are required, with no default
# (canon 12-11): `population` of t_summary, f_km and km_simple, and
# `param` of f_km, km_simple and forest_hr (km_simple follows f_km:
# canon 12-13 row, no SR row of its own yet).  Spec: SR0742 (t_summary's
# arguments), SR0820 (f_km's), SR0806 (km_simple's), SR0834 (forest_hr's),
# SR0813 / SR0830 (the parameter of f_km / forest_hr), SR0859 (the defaults).

req_resolve <- function(name, ..., kind = "table") {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: R-1", paste0("kind: ", kind), "label: Required",
               "template:", paste0("  name: tflspec_v1/", name), paste0("  ", c(...))), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

test_that("SR0867 t_summary, f_km and km_simple stop without population: it is required", {
  expect_error(req_resolve("t_summary", "by: TRT01A", "continuous: [AGE]"),
               "tflspec_v1/t_summary needs population", fixed = TRUE)
  expect_error(req_resolve("f_km", "by: TRT01A", "param: OS", kind = "figure"),
               "tflspec_v1/f_km needs population", fixed = TRUE)
  expect_error(req_resolve("f_km_fn", "param: OS", "by: TRT01A", kind = "figure"),
               "tflspec_v1/f_km_fn needs population", fixed = TRUE)
  # given, they resolve
  expect_s3_class(req_resolve("t_summary", "population: SAF", "by: TRT01A", "continuous: [AGE]"), "tfl_output")
})

test_that("SR0744 SR0745 t_summary stops without by, and with neither continuous nor categorical", {
  expect_error(req_resolve("t_summary", "population: SAF", "continuous: [AGE]"),
               "tflspec_v1/t_summary needs by", fixed = TRUE)
  expect_error(req_resolve("t_summary", "population: SAF", "by: TRT01A"),
               "continuous or categorical", fixed = TRUE)
  # either one is enough
  expect_s3_class(req_resolve("t_summary", "population: SAF", "by: TRT01A", "categorical: [SEX]"), "tfl_output")
})

test_that("SR0804 SR0813 SR0830 f_km, km_simple and forest_hr stop without param: it is required", {
  expect_error(req_resolve("f_km_fn", "population: FAS", "by: TRT01A", kind = "figure"),
               "tflspec_v1/f_km_fn needs param", fixed = TRUE)
  expect_error(req_resolve("f_km", "population: FAS", "by: TRT01A", kind = "figure"),
               "tflspec_v1/f_km needs param", fixed = TRUE)
  expect_error(req_resolve("f_forest_hr", "by: TRT01A", kind = "figure"),
               "tflspec_v1/f_forest_hr needs param", fixed = TRUE)
  # (and `ref`, the reference arm: required too, no default, SR0833)
  expect_error(req_resolve("f_forest_hr", "param: PFS", "by: TRT01A", kind = "figure"),
               "tflspec_v1/f_forest_hr needs ref", fixed = TRUE)
  # the parameter feeds adtte_sub's where
  o <- req_resolve("f_forest_hr", "param: PFS", "by: TRT01A", "ref_group: Control", kind = "figure")
  rows <- stats::setNames(o$data, vapply(o$data, `[[`, "", "id"))
  expect_identical(as.character(rows$adtte_sub$where), "PARAMCD == \"PFS\"")
  o <- req_resolve("f_km_fn", "population: FAS", "param: PFS", "by: TRT01A", kind = "figure")
  rows <- stats::setNames(o$data, vapply(o$data, `[[`, "", "id"))
  expect_identical(as.character(rows$adtte_sub$where), "PARAMCD == \"PFS\"")
})

test_that("SR0199 a report names its template as <series>/<name>; two or more only as a list (1-7-3)", {
  one <- req_resolve("t_summary", "population: SAF", "by: TRT01A", "continuous: [AGE]")
  expect_identical(attr(one, "template"), "tflspec_v1/t_summary")
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: R-2", "kind: table", "label: Two",
               "template:", "  name: [tflspec_v1/page_standard, tflspec_v1/style_table]",
               "content:", "  - table_plan: {cols: TRT01A}"), f)
  two <- tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
  expect_s3_class(two, "tfl_output")
  expect_identical(attr(two, "template"), "tflspec_v1/page_standard+style_table")
  # no series in the name: the template is not found
  writeLines(c("id: R-3", "kind: table", "label: Bare",
               "template:", "  name: t_summary", "  population: SAF", "  by: TRT01A",
               "  continuous: [AGE]"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = list(settings = list())))
})
