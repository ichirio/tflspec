# Rows of chapter 3 that no test named (f_trend): one basic check each.

rt_resolve <- function(...) {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-1", "kind: figure", "label: Vital signs, mean change", "template:",
               "  name: tflspec_v1/f_trend", "  population: SAF", "  from: ADVS",
               "  param: SYSBP", "  by: TRT01A", "  value: CHG", ...), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

rt_code <- function(...) paste(tfl_content_code(rt_resolve(...)), collapse = "\n")

test_that("SR0980 f_trend's data are the subjects' row and the records' row, narrowed by the parameter and where", {
  o <- rt_resolve("  where: !r ANL01FL == \"Y\"")
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(names(r), c("adsl_sub", "rec_sub"))
  expect_identical(as.character(r$rec_sub$where), "PARAMCD == \"SYSBP\" & ANL01FL == \"Y\"")
})

test_that("SR0984 f_trend's group colours are the figure style's treatment colours; colours gives the others", {
  expect_match(rt_code(), "scale_colour_tfl(palette = \"treatment\"", fixed = TRUE)
  code <- rt_code("  colours: {Drug X: red, Control: blue}")
  expect_match(code, "scale_colour_manual(", fixed = TRUE)
  expect_false(grepl("palette = \"treatment\"", code, fixed = TRUE))
})
