# tflspec's adtte: ggsurvfit's, attached by an earlier test, has no TRT01A
# (under devtools::test() the helpers' copy is behind it)
adtte <- tflspec::adtte

test_that("in a study: km with plot: risk_title, the code carries it and rebuilds the same", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  data <- tplfig_study(d, c("adsl", "adtte"), "KMR-2")
  mk <- function(id, plot) {
    o <- tfl_set_report_set(tfl_output(id, "figure", label = "KM",
                    data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                             list(step = "param", value = "PFS"))),
                    template = km_form_template("km_survival", by = "TRT01A")), "SAF")
    o$plot <- plot
    o
  }
  x <- tplfig_check(mk("F-9-rt", list(risk_title = "Number at risk")), d, data)
  expect_match(paste(x$a, collapse = "
"), "risk_title = \"Number at risk\"", fixed = TRUE)
  y <- tplfig_check(mk("F-9-rd", NULL), d, data)
  expect_false(grepl("risk_title", paste(y$a, collapse = "
"), fixed = TRUE))
})

# ---- the plot: keys a km report may carry ------------------------------------

# a report of the km layout in a study, written as one of the removed forms
km_plot_report <- function(nm, plot = NULL) {
  o <- tfl_set_report_set(tfl_output(paste0("F-9-", nm), "figure", label = "KM",
                  data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                           list(step = "param", value = "PFS"))),
                  template = km_form_template(nm, by = "TRT01A", ci = "band",
                                              median_line = TRUE, censor_marks = TRUE)), "SAF")
  if (length(plot)) o$plot <- plot
  o
}

test_that("tfl_check_spec() accepts the plot: keys the km template reads, risk_title among them", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  tplfig_study(d, c("adsl", "adtte"), "KMR-7")
  figure_errors <- function(plot, nm = "km_survival") {
    o <- km_plot_report(nm, plot)
    tfl_write_output(o, file.path(d, "spec", "outputs", paste0(o$id, ".yml")))
    p <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
    p[p$part == "figure" & p$level == "error", , drop = FALSE]
  }
  for (nm in c("km_survival", "km_cumulative")) {
    expect_identical(nrow(figure_errors(list(risk_title = "Patients at risk"), nm)), 0L, info = nm)
    # the other keys the types read from plot: (the title, axes, legend and theme)
    ok <- list(risk_title = "N at risk", title = "KM", x_label = "Months", y_label = "Probability",
               legend = "bottom", theme = "minimal", base_size = 11, y_min = 0, y_max = 1,
               x_min = 0, x_max = 24, x_by = 6, y_by = 0.25)
    expect_identical(nrow(figure_errors(ok, nm)), 0L, info = nm)
  }
  # a key that is no figure setting is still an error, risk_title beside it or not
  e <- figure_errors(list(risk_title = "N at risk", no_such_key = 1))
  expect_identical(e$item, "plot$no_such_key")
  expect_match(e$message, "is not a figure setting")
})
