# SR1289, SR1290 (spec 5-5-3-2, 5-5-3-3): a report template that has a header of its own as default and an
# automatic one behind it is written in full with `col_header: ~` ("this default"), so that the header stays
# the template's: it gives way to the automatic one when it no longer fits, as in the report not written in full.
# (A report template with no row for this in spec chapter 5-5-3 yet: the PM is asked for one.)
rp_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "RP-1"))
  copy_series_templates(d, series = "tflspec_v1")
  d
}

test_that("SR1289 SR1290: written in full, a report template with a header of its own keeps it the template's: a ref_group added after gives the same header as without the full form", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- rp_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  for (n in c("t_ae_soc_pt", "t_ae_ser_soc_pt")) {
    mk <- function(args) tfl_output("T-1", "table", label = n, template = list(name = paste0("tflspec_v1/", n), args = args))
    short <- mk(list(ref_group = "Control"))
    full <- tfl_report_params(mk(list()), st, "full")
    expect_null(full$template$args$col_header, info = n)
    expect_true("col_header" %in% names(full$template$args), info = n)
    full$template$args$ref_group <- "Control"
    a <- attr(tfl_template_resolve(short, study = d), "col_header")
    b <- attr(tfl_template_resolve(full, study = d), "col_header")
    expect_identical(b, a, info = n)
    expect_identical(b$source, "template", info = n)
  }
})
