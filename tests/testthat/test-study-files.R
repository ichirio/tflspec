test_that("the series layout and the study files come from their tables", {
  expect_identical(tflspec:::.series_spec_file("s"), file.path("s", "series.yml"))
  expect_identical(tflspec:::.series_template_file("s", "demog"),
                   file.path("s", "templates", "demog.yml"))
  expect_identical(tflspec:::.study_path("study", "d"), file.path("d", "study.yml"))
  expect_identical(tflspec:::.study_path(c("data", "outputs")),
                   file.path("spec", c("data.yml", "outputs")))
  expect_identical(tflspec:::.file_safe("T-14.1 a/b"), "T-14.1_a_b")
})
