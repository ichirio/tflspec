# Moved out of tests/testthat/test-ard-blank-notes.R (attic).

test_that("a template's own code (!nzchar(chr)) is no note; the report's own rows are", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "CS-1")
  copy_series_templates(d, series = "tflspec_v1")
  for (id in c("T-D", "T-S", "T-DI")) {
    tfl_write_output(tfl_set_report_set(tfl_output(id, "table",
      template = list(name = c("T-D" = "demog", "T-S" = "summary", "T-DI" = "disposition")[[id]],
                      by = "TRT01A", continuous = "AGE", categorical = "EOSSTT")), "SAF"),
      file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  expect_true(any(grepl("nzchar", unlist(lapply(c("T-D", "T-S", "T-DI"), function(id)
    tfl_ard_code(d |> tfl_read_study_spec(), output_id = id, save = FALSE))))))
  p <- tfl_check_spec(d)
  expect_false(any(grepl("a blank is NA", p$message)))
})
