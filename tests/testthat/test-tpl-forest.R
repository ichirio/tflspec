
test_that("SR0837 forest_hr without by is an error naming the template and the argument", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-9", "kind: figure", "label: Forest",
               "template:", "  name: tflspec_v1/f_forest_hr", "  param: OS"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = list(settings = list())),
               "tflspec_v1/f_forest_hr needs by", fixed = TRUE)
})
