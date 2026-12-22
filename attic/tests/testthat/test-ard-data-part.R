# Moved out of tests/testthat/test-ard-data-part.R (attic).

test_that("a YAML study: the listing's data and analysis set through the sheets; a figure built from its analysis data", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggsurvfit")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adtte")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  invisible(.test_study_init(d, adam = "adam", study_id = "XYZ"))
  copy_series_templates(d, series = "tflspec_v1")
  out <- file.path(d, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  # a listing of an analysis data
  l <- spec_output("listing", "L-1", content = list(tfl_item("plan_listing", list(
    cols = list(tfl_call("listing_col", list(vars = "USUBJID")))))))
  l$data <- list(source = "dataset", data = "adae_ser")
  l$ard <- list(analysis_data = list(list(id = "adae_ser", from = "ADAE",
                                          where = tfl_r("AESER == \"Y\""))))
  tfl_write_output(l, file.path(out, "L-1.yml"))
  l2 <- l
  l2$id <- "L-2"
  l2$data <- list(source = "dataset", data = "adae_sub")
  l2$ard <- list(analysis_data = list(list(id = "adae_sub", from = "ADAE", population = "SAF")))
  tfl_write_output(l2, file.path(out, "L-2.yml"))
  b <- tfl_sheets_from_yaml(d)
  ls <- b$listing$listings
  expect_identical(ls$data[ls$output_id == "L-1"], "adae_ser")
  expect_identical(ls$population_id[ls$output_id == "L-2"], "SAF")
  to <- file.path(d, "back")
  copy_series_templates(to, series = "tflspec_v1")
  invisible(suppressWarnings(tfl_yaml_from_sheets(b, to)))
  back <- tfl_read_outputs(to)
  expect_identical(back[["L-1"]]$data$data, "adae_ser")
  expect_identical(back[["L-2"]]$data$data, "adae_sub")
  expect_identical(back[["L-2"]]$ard$analysis_data, list(list(id = "adae_sub", from = "ADAE", population = "SAF")))
  # a KM figure from its analysis data (the OS records)
  f <- spec_output("figure", "F-1", content = list())
  f$data <- list(steps = list(list(step = "read", data = "adtte_os")))
  f$template <- c(list(name = "km"), km_survival_args(by = "TRT01A"))
  f$ard <- list(analysis_data = list(list(id = "adtte_os", from = "ADTTE",
                                          where = tfl_r("PARAMCD == \"OS\""))))
  tfl_write_output(f, file.path(out, "F-1.yml"))
  st <- tfl_read_study_spec(d)
  code <- tfl_ard_code(st, "F-1", part = "data")
  expect_true(any(grepl("^adtte_os <- ", code)))
  rtf <- tfl_run_output("F-1", d)
  expect_true(file.exists(rtf))
  expect_match(paste(readLines(rtf, warn = FALSE), collapse = " "), "\\pict", fixed = TRUE)
})
