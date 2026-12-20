# Moved out of tests/testthat/test-tpl-km-risk.R (attic).

test_that("km as the survival, its band too: ggsurvfit's risk table, a layer of the curves", {
  for (nm in c("none", "band")) {
    x <- tfl_template_expand("km", km_survival_args(param = "PFS", by = "TRT01A", ci = nm, pvalue = FALSE))
    fns <- vapply(x$content, `[[`, "", "fn")
    expect_false("risk_table" %in% fns, info = nm)
    rt <- x$content[[which(fns == "call")]]$args
    expect_identical(rt$fn, "add_risktable")
    expect_identical(rt$args$stats_label, "Number of Patients at Risk")
    expect_identical("km_ci" %in% fns, nm == "band")
    expect_true("hline" %in% fns)
    expect_identical(x$call_steps, 6L)
    expect_identical(x$plot$add[[1L]]$fn, "scale_x_continuous")
  }
})

test_that("km as the survival: a report's own items go on the curves", {
  skip_if_not_installed("ggsurvfit")
  df <- adtte[adtte$PARAMCD == "PFS", ]
  p <- tfl_tpl(df, "km", by = TRT01A, y_type = "survival", median_line = TRUE, risk_table = TRUE, ci = "band", pvalue = TRUE, censor_marks = TRUE, legend = "inside") + ggplot2::geom_vline(xintercept = 6)
  expect_s3_class(p, "ggsurvfit")
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), NA)))
  expect_identical(tplfig_png(tfl_tpl(df, "km", by = TRT01A, y_type = "survival", median_line = TRUE, risk_table = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE, legend = "inside")),
                   tplfig_png(tfl_tpl(df, "km", by = "TRT01A", y_type = "survival", median_line = TRUE, risk_table = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE, legend = "inside")))
})

test_that("in a study: A (the data steps, the call) = B (the design) = the template SPEC", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  data <- tplfig_study(d, c("adsl", "adtte"), "KMR-1")
  for (nm in c("km_survival", "km_cumulative")) {
    o <- tfl_set_report_set(tfl_output(paste0("F-9-", nm), "figure", label = "KM",
                    data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                             list(step = "param", value = "PFS"))),
                    template = km_form_template(nm, by = "TRT01A"),
                    content = list(tfl_item("geom_vline", list(xintercept = 6, linetype = "dotted")),
                                   tfl_item("labs", list(y = "Progression-free")))), "SAF")
    x <- tplfig_check(o, d, data)
    expect_match(paste(x$a, collapse = "\n"),
                 "content <- tflspec::tfl_tpl(adtte_sub, \"km\",", fixed = TRUE, info = nm)
    # (the axis titles' width, the study's figure style's: written)
    expect_match(paste(x$a, collapse = "\n"), "axis_title_width = 50", fixed = TRUE, info = nm)
  }
})

test_that("km as the survival and the cumulative form: a report's plot: risk_title is the risk table's heading", {
  for (nm in c("km_survival", "km_cumulative")) {
    title_of <- function(plot = NULL) {
      x <- tfl_template_expand("km", km_form_template(nm, param = "PFS", by = "TRT01A", plot = plot)$args)
      rt <- Filter(function(it) identical(it$args$fn, "add_risktable"), x$content)
      rt[[1L]]$args$args$stats_label
    }
    expect_identical(title_of(), "Number of Patients at Risk")
    expect_identical(title_of(list(x_label = "Months")), "Number of Patients at Risk")
    expect_identical(title_of(list(risk_title = "Number at risk")), "Number at risk")
  }
})
