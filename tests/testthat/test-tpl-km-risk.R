# tflspec's adtte: ggsurvfit's, attached by an earlier test, has no TRT01A
# (under devtools::test() the helpers' copy is behind it)
adtte <- tflspec::adtte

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
    o <- tfl_output(paste0("F-9-", nm), "figure", common = list(population = "SAF"), label = "KM",
                    extends = "defaults",
                    data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                             list(step = "param", value = "PFS"))),
                    template = km_form_template(nm, by = "TRT01A"),
                    content = list(tfl_item("geom_vline", list(xintercept = 6, linetype = "dotted")),
                                   tfl_item("labs", list(y = "Progression-free"))))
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

test_that("in a study: km with plot: risk_title, the code carries it and rebuilds the same", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  data <- tplfig_study(d, c("adsl", "adtte"), "KMR-2")
  mk <- function(id, plot) {
    o <- tfl_output(id, "figure", common = list(population = "SAF"), label = "KM",
                    extends = "defaults",
                    data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                             list(step = "param", value = "PFS"))),
                    template = km_form_template("km_survival", by = "TRT01A"))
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
  o <- tfl_output(paste0("F-9-", nm), "figure", common = list(population = "SAF"), label = "KM",
                  extends = "defaults",
                  data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                           list(step = "param", value = "PFS"))),
                  template = km_form_template(nm, by = "TRT01A", ci = "band",
                                              median_line = TRUE, censor_marks = TRUE))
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
