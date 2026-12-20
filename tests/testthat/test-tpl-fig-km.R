# The km layout, written as the survival or the cumulative form (the
# arguments km_survival_args() / km_cumulative_args() give), called as a
# table's are: tfl_tpl(<data>, "km", ...); FDA STF Figures 1, 4 and 13 as
# report definitions on km.

# ADTTE's parameter TTDISC (time to permanent discontinuation of
# treatment) made from ADSL: the first dose to the last, CNSR 0 when the
# treatment ended early
tplkm_ttdisc <- function(adsl) {
  s <- adsl[!is.na(adsl$TRTSDT) & !is.na(adsl$TRTEDT), ]
  data.frame(STUDYID = s$STUDYID, USUBJID = s$USUBJID, TRT01A = s$TRT01A,
             PARAMCD = "TTDISC", PARAM = "Time to Permanent Discontinuation of Treatment (days)",
             STARTDT = s$TRTSDT, ADT = s$TRTEDT,
             AVAL = as.numeric(s$TRTEDT - s$TRTSDT) + 1,
             CNSR = as.integer(!s$EOTSTT %in% "DISCONTINUED"), stringsAsFactors = FALSE)
}

test_that(".tpl_plot_over(): the template's add is joined once", {
  b <- list(title = "T", add = list(list(fn = "scale_x_continuous"), list(fn = "scale_y_continuous")))
  o <- list(add = list(list(fn = "annotate")))
  once <- tflspec:::.tpl_plot_over(b, o)
  expect_identical(vapply(once$add, `[[`, "", "fn"),
                   c("scale_x_continuous", "scale_y_continuous", "annotate"))
  expect_identical(tflspec:::.tpl_plot_over(b, once)$add, once$add)
})

test_that("SR0808 km_simple without by is an error naming the template and the argument", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/f_km_fn", "  population: FAS", "  param: OS"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = list(settings = list())),
               "tflspec_v1/f_km_fn needs by", fixed = TRUE)
})
