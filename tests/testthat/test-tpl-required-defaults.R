# Arguments the template's purpose does not fix are required, with no default
# (canon 12-11): `population` of tflspec_summary, km_1 and km_simple, and
# `param` of km_1, km_simple and forest_hr (km_simple follows km_1:
# canon 12-13 row, no SR row of its own yet).  Spec: SR0742 (tflspec_summary's
# arguments), SR0820 (km_1's), SR0806 (km_simple's), SR0834 (forest_hr's),
# SR0813 / SR0830 (the parameter of km_1 / forest_hr), SR0859 (the defaults).

req_resolve <- function(name, ..., kind = "table") {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: R-1", paste0("kind: ", kind), "label: Required",
               "template:", paste0("  name: tflspec_v1/", name), paste0("  ", c(...))), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

test_that("tflspec_summary, km_1 and km_simple stop without population: it is required", {
  expect_error(req_resolve("tflspec_summary", "by: TRT01A", "continuous: [AGE]"),
               "tflspec_v1/tflspec_summary needs population", fixed = TRUE)
  expect_error(req_resolve("km_1", "by: TRT01A", "param: OS", kind = "figure"),
               "tflspec_v1/km_1 needs population", fixed = TRUE)
  expect_error(req_resolve("km_simple", "param: OS", "by: TRT01A", kind = "figure"),
               "tflspec_v1/km_simple needs population", fixed = TRUE)
  # given, they resolve
  expect_s3_class(req_resolve("tflspec_summary", "population: SAF", "by: TRT01A", "continuous: [AGE]"), "tfl_output")
})

test_that("km_1, km_simple and forest_hr stop without param: it is required", {
  expect_error(req_resolve("km_simple", "population: FAS", "by: TRT01A", kind = "figure"),
               "tflspec_v1/km_simple needs param", fixed = TRUE)
  expect_error(req_resolve("km_1", "population: FAS", "by: TRT01A", kind = "figure"),
               "tflspec_v1/km_1 needs param", fixed = TRUE)
  expect_error(req_resolve("forest_hr", "by: TRT01A", kind = "figure"),
               "tflspec_v1/forest_hr needs param", fixed = TRUE)
  # the parameter feeds adtte_sub's where
  o <- req_resolve("forest_hr", "param: PFS", "by: TRT01A", kind = "figure")
  rows <- stats::setNames(o$data, vapply(o$data, `[[`, "", "id"))
  expect_identical(as.character(rows$adtte_sub$where), "PARAMCD == \"PFS\"")
  o <- req_resolve("km_simple", "population: FAS", "param: PFS", "by: TRT01A", kind = "figure")
  rows <- stats::setNames(o$data, vapply(o$data, `[[`, "", "id"))
  expect_identical(as.character(rows$adtte_sub$where), "PARAMCD == \"PFS\"")
})
