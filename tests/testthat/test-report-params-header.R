# SR1508 (spec 5-5-3-2-1), with SR1289, SR1290 (5-5-3-2, 5-5-3-3): a report template that has a header of its own as default and an
# automatic one behind it is written in full with `col_header: ~` ("this default"), so that the header stays
# the template's: it gives way to the automatic one when it no longer fits, as in the report not written in full.
rp_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "RP-1"))
  copy_series_templates(d, series = "tflspec_v1")
  d
}

test_that("SR1508: written in full, a report template with a header of its own keeps it the template's: the same header as without the full form", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- rp_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  for (n in c("t_ae_soc_pt", "t_ae_ser_soc_pt")) {
    mk <- function(args) tfl_output("T-1", "table", label = n, template = list(name = paste0("tflspec_v1/", n), args = args))
    short <- mk(list())
    full <- tfl_report_params(mk(list()), st, "full")
    expect_null(full$template$args$col_header, info = n)
    expect_true("col_header" %in% names(full$template$args), info = n)
    a <- attr(tfl_template_resolve(short, study = d), "col_header")
    b <- attr(tfl_template_resolve(full, study = d), "col_header")
    expect_identical(b, a, info = n)
    expect_identical(b$source, "template", info = n)
  }
})

test_that("SR1508: after the full form, the template's header gives way to the automatic one when a column has no line (SR1402); a header the user wrote is kept as written and stops when it does not fit", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- rp_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  n <- "t_ae_soc_pt"
  mk <- function(args) tfl_output("T-1", "table", label = n, template = list(name = paste0("tflspec_v1/", n), args = args))
  more <- list(ref_group = "Control", compare = list("Drug X"))
  # (1) the template's header has no line for the risk difference: the automatic one stands, as without the full form
  short <- mk(more)
  full <- tfl_report_params(mk(list()), st, "full")
  full$template$args[names(more)] <- more
  a <- attr(tfl_template_resolve(short, study = d), "col_header")
  b <- attr(tfl_template_resolve(full, study = d), "col_header")
  expect_identical(a$source, "automatic")
  expect_gt(length(a$fell_back), 0L)
  expect_identical(b, a)
  # (2) a header the user wrote is written out as it is, and still stops when a column has no line
  mine <- list(list(line = "1", cols = "row_label"),
               list(line = "1", cols = ".values", span = "each", text = "{col}\n(N={n})\nn (%)"))
  own <- mk(list(col_header = mine))
  full2 <- tfl_report_params(own, st, "full")
  expect_identical(lapply(full2$template$args$col_header, function(x) x[intersect(c("line", "cols", "span", "text"), names(x))]), mine)
  expect_no_error(tfl_template_resolve(full2, study = d))
  full2$template$args[names(more)] <- more
  expect_error(tfl_template_resolve(full2, study = d))
})
