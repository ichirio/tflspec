# The km layout, written as the survival or the cumulative form (the
# arguments km_survival_args() / km_cumulative_args() give), called as a
# table's are: tfl_tpl(<data>, "km", ...); FDA STF Figures 1, 4 and 13 as
# report definitions on km.

test_that("SR0808 km_simple without by is an error naming the template and the argument", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/f_km_fn", "  population: FAS", "  param: OS"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = list(settings = list())),
               "tflspec_v1/f_km_fn needs by", fixed = TRUE)
})
