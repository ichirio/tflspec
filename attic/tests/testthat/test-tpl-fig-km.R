# Moved out of tests/testthat/test-tpl-fig-km.R (attic).

# the layers' data of a figure (its build), to compare two figures
tplkm_pd <- function(p) {
  lapply(ggplot2::ggplot_build(p)$data, function(d) d[setdiff(names(d), "PANEL")])
}

test_that("km: the survival and the cumulative form; the layers they expand into", {
  tt <- tfl_templates()
  expect_true(tt$ai[tt$name == "km"])
  p <- tfl_template_params("km")
  # the study's variable required, no default
  expect_true(p$by$required)
  expect_null(p$by$default)
  # the former templates and FDA STF's: gone (report definitions now)
  gone <- c("km_simple", "km_risk_table", "km_ci", "km_disc", "km_ae_onset", "km_lfu")
  expect_false(any(gone %in% tt$name))
  expect_error(tfl_template_expand("km_simple", list(param = "PFS", by = "TRT01A")), "km_simple")
  # the expansion: the defaults' layers
  fns <- function(e) vapply(e$content, `[[`, "", "fn")
  calls <- function(e) unlist(lapply(e$content, function(it) if (identical(it$fn, "call")) it$args$fn))
  s <- tfl_template_expand("km", km_survival_args(param = "PFS", by = "TRT01A"))
  expect_identical(fns(s), c("km_curve", "censor_mark", "hline", "call", "call"))
  expect_identical(calls(s), c("add_risktable", "add_pvalue"))
  expect_null(s$content[[1L]]$args$type)
  expect_identical(s$plot$legend, "inside")
  k <- tfl_template_expand("km", km_cumulative_args(param = "TTDISC", by = "TRT01A", time_unit = "weeks"))
  expect_identical(fns(k), c("km_curve", "call", "call", "call"))
  expect_identical(calls(k), c("geom_errorbar", "add_risktable", "add_pvalue"))
  expect_identical(k$content[[1L]]$args$type, "risk")
  expect_identical(k$plot$legend, "bottom")
  expect_identical(k$plot$y_label, "Cumulative Percentage of Subjects")
  # `by`: required
  expect_error(tfl_template_expand("km", km_survival_args(param = "PFS")), "by")
})

test_that("the former km_simple / km_risk_table / km_ci: km with arguments, the same expansion", {
  before <- readRDS(test_path("fixtures", "tpl-km-before.rds"))
  # (the p-value off: the former templates had none)
  as_of <- list(km_simple = list(risk_table = FALSE, median_line = FALSE, pvalue = FALSE),
                km_risk_table = list(pvalue = FALSE),
                km_ci = list(ci = "band", pvalue = FALSE))
  for (nm in names(as_of)) {
    x <- tfl_template_expand("km", do.call(km_survival_args, c(list(param = "PFS", by = "TRT01A"), as_of[[nm]])))
    # (the items say the template they are from)
    want <- before[[nm]]
    want$content <- lapply(want$content, function(it) {
      it$from <- "template:km"
      # (the median line dashed, the figure style's since SR1216)
      if (identical(it$args$linetype, "twodash")) it$args$linetype <- "dashed"
      it
    })
    # (the time's unit: now the call's first step, the steps the same)
    want$call_steps <- want$call_steps + 1L
    # (the subjects with an empty group left out, with a warning: the
    # call's step before the time's unit)
    at <- match("time_unit", vapply(want$data$steps, `[[`, "", "step"))
    # (the subjects with no time or censoring flag left out too, and a
    # dataset of several parameters stopped: the call's steps before them)
    want$data$steps <- append(want$data$steps, list(
      list(step = "code",
           label = "one parameter only: several in the data would be pooled",
           code = paste0("if (\"PARAMCD\" %in% names(df) && length(unique(df$PARAMCD)) > 1) {\n",
                         "  stop(\"km: the data has more than one PARAMCD (\", ",
                         "toString(sort(unique(df$PARAMCD))),\n",
                         "       \"); give `param`, the one to analyse\", call. = FALSE)\n}")),
      list(step = "filter",
           expr = "!is.na(TRT01A)",
           label = "the subjects with an empty TRT01A have no curve: left out, with a warning",
           warn = "km: {n} subjects with an empty TRT01A were left out"),
      list(step = "filter",
           expr = "!is.na(AVAL) & !is.na(CNSR)",
           label = "the subjects with no AVAL or CNSR have no place on a curve: left out, with a warning",
           warn = "km: {n} subjects with a missing AVAL or CNSR were left out")), at - 1L)
    want$call_steps <- want$call_steps + 3L
    # (the axis titles' width, a parameter since canon 11-28: the
    # template's default, 50; where it sits among the settings aside)
    want$plot$axis_title_width <- 50
    if (setequal(names(x$plot), names(want$plot))) want$plot <- want$plot[names(x$plot)]
    for (k in c("content", "plot", "data", "call_steps")) {
      expect_identical(x[[k]], want[[k]], info = paste(nm, k))
    }
  }
})

test_that("tfl_tpl(): a column bare or as text draws the same; the other figures as their functions", {
  skip_if_not_installed("ggsurvfit")
  # (compared within this R: a figure's built data differs a little between
  # ggplot2 / ggsurvfit versions and platforms, so no stored copy)
  adtte <- tflspec::adtte  # (not ggsurvfit's, attached before tflspec)
  df <- adtte[adtte$PARAMCD == "PFS", ]
  for (nm in c("survival", "cumulative")) {
    form <- if (nm == "survival") km_survival_args() else km_cumulative_args()
    expect_equal(tplkm_pd(do.call(tfl_tpl, c(list(df, "km", by = quote(TRT01A)), form))),
                 tplkm_pd(do.call(tfl_tpl, c(list(df, "km", by = "TRT01A"), form))),
                 tolerance = 1e-8, info = nm)
  }
  # the survival form's arguments: the layout's with its defaults
  expect_equal(tplkm_pd(do.call(tfl_tpl, c(list(df, "km", by = quote(TRT01A)), km_survival_args(ci = "band")))),
               tplkm_pd(tfl_tpl(df, "km", by = TRT01A, ci = "band", median_line = TRUE, pvalue = TRUE,
                                legend = "inside")), tolerance = 1e-8)
  # the other figures: tfl_tpl() as their functions
  sb <- advs[advs$PARAMCD == "SYSBP", ]
  sb$AVISIT <- stats::reorder(factor(sb$AVISIT), sb$AVISITN)
  expect_identical(tplkm_pd(suppressWarnings(tfl_tpl(sb, "mean_se", group = TRT01A, param = "SYSBP"))),
                   tplkm_pd(suppressWarnings(tpl_mean_se(sb, group = TRT01A, param = "SYSBP"))))
  wf <- adtr[adtr$AVISIT == "WEEK 12", ]
  expect_identical(tplkm_pd(tfl_tpl(wf, "waterfall", value = PCHG)),
                   tplkm_pd(tpl_waterfall(wf, value = PCHG)))
})

test_that("km: the arguments and what the design has for them", {
  x <- function(...) tfl_template_expand("km", list(param = "PFS", by = "TRT01A", ...))
  fns <- function(e) vapply(e$content, `[[`, "", "fn")
  calls <- function(e) unlist(lapply(e$content, function(it) if (identical(it$fn, "call")) it$args$fn))
  steps <- function(e) vapply(e$data$steps, `[[`, "", "step")
  # the layout's defaults: the curves, the censor marks, the number at risk
  e <- x()
  expect_identical(fns(e), c("km_curve", "censor_mark", "call"))
  expect_identical(calls(e), "add_risktable")
  # the confidence interval: a band, or bars at the axis's times
  expect_true("km_ci" %in% fns(x(ci = "band")))
  e <- x(ci = "bars")
  expect_identical(calls(e), c("geom_errorbar", "add_risktable"))
  expect_match(e$data$steps[[length(e$data$steps)]]$code, "summary(fit, times = x_breaks", fixed = TRUE)
  bars <- x(ci = "bars", ci_times = c(4, 8))$data$steps
  expect_true(any(vapply(bars, function(s) grepl("times = c(4, 8)", s$code %||% "", fixed = TRUE), NA)))
  # the y axis: the risk, in %
  e <- x(y_type = "risk", y_percent = TRUE)
  expect_identical(e$content[[1L]]$args$type, "risk")
  expect_identical(e$plot$y_label, "Cumulative Percentage of Subjects")
  expect_null(e$plot$y_by)
  expect_identical(e$plot$add[[2L]]$fn, "scale_y_continuous")
  # the p-value, the median's line, no censor marks, no risk table
  expect_identical(calls(x(pvalue = TRUE)), c("add_risktable", "add_pvalue"))
  expect_true("hline" %in% fns(x(median_line = TRUE)))
  expect_false("censor_mark" %in% fns(x(censor_marks = FALSE)))
  e <- x(risk_table = FALSE)
  expect_null(calls(e))
  expect_identical(e$call_steps, 5L)
  expect_identical(e$data$steps[[length(e$data$steps) - 1L]]$step, "time_unit")
  # the axis: its end and step
  e <- x(x_max = 52, x_step = 4)
  expect_identical(e$data$steps[[length(e$data$steps)]]$code, "x_breaks <- seq(0, 52, by = 4)")
  # the data steps: the event, the unit, no parameter (ADSL)
  e <- tfl_template_expand("km", list(data = "ADSL", by = "TRT01A", time = "TRTDURD", time_unit = "weeks",
                                      event = "EOTSTT == \"DISCONTINUED\""))
  expect_identical(steps(e), c("read", "derive", "code", "filter", "filter", "time_unit", "survfit", "code"))
  expect_identical(e$data$steps[[2L]]$expr, "as.integer(!(EOTSTT == \"DISCONTINUED\"))")
  expect_identical(e$data$steps[[7L]]$censor, "CNSR")
  expect_identical(e$data$steps[[6L]]$unit, "weeks")
  # (no parameter: the check of one is the data's, which has no PARAMCD here)
  expect_match(e$data$steps[[3L]]$code, "PARAMCD", fixed = TRUE)
  # the escape hatch: any other setting
  expect_identical(x(plot = list(dpi = 150))$plot$dpi, 150)
  # the parameters: their stage and tier
  p <- tfl_template_params("km")
  st <- vapply(p, `[[`, "", "step")
  expect_identical(sort(names(st)[st == "data"]),
                   c("data", "event", "param", "population", "subset", "where"))
  expect_true(all(c("ci", "risk_table", "x_max", "x_step", "y_label") %in%
                    names(p)[vapply(p, `[[`, "", "tier") == "usual"]))
  expect_identical(p$by$tier, "required")
  expect_false(any(c("group", "x_by", "y_by", "risk_stats") %in% names(p)))
})

test_that("tfl_tpl(): a figure's call; the data step's parameters are not its", {
  skip_if_not_installed("ggsurvfit")
  df <- tplkm_ttdisc(adsl)
  p <- tfl_tpl(df, "km", by = TRT01A, y_type = "risk", y_percent = TRUE, ci = "bars", risk_table = TRUE, median_line = FALSE, pvalue = TRUE, censor_marks = FALSE, legend = "bottom", time_unit = "weeks", x_max = 52, x_step = 4)
  expect_s3_class(p, "ggsurvfit")
  b <- ggplot2::ggplot_build(p)
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"), NA)))
  # the y axis: 1 - S(t), from 0 up
  expect_identical(b$data[[1L]]$y[1L], 0)
  expect_error(tfl_tpl(df, "km", by = TRT01A, y_type = "risk", y_percent = TRUE, ci = "bars", risk_table = TRUE, median_line = FALSE, pvalue = TRUE, censor_marks = FALSE, legend = "bottom", param = "TTDISC"), "the program's data step")
  expect_error(tfl_tpl(df, "km", by = TRT01A, y_type = "risk", y_percent = TRUE, ci = "bars", risk_table = TRUE, median_line = FALSE, pvalue = TRUE, censor_marks = FALSE, legend = "bottom", colour = "red"), "no parameter")
  expect_error(tfl_tpl(df, "km", TRT01A), "by name")
  expect_error(tfl_tpl(df, "km"), "by")
  # the escape hatch: `plot =`
  q <- tfl_tpl(df, "km", by = TRT01A, y_type = "risk", y_percent = TRUE, ci = "bars", risk_table = TRUE, median_line = FALSE, pvalue = TRUE, censor_marks = FALSE, legend = "bottom", plot = list(title = "Figure 1"))
  expect_identical(q$labels$title, "Figure 1")
  # a draft's `plot$add` goes after the template's own, not instead of them
  q <- tfl_tpl(df, "km", by = TRT01A, y_type = "risk", y_percent = TRUE, ci = "bars", risk_table = TRUE, median_line = FALSE, pvalue = TRUE, censor_marks = FALSE, legend = "bottom", time_unit = "weeks", x_step = 4,
               plot = list(add = list(list(fn = "annotate", args = list(
                 geom = "label", x = -Inf, y = Inf, label = "Median 10 (95% CI 8, 12)")))))
  expect_true(any(vapply(q$layers, function(l) inherits(l$geom, "GeomLabel"), NA)))
  yl <- ggplot2::ggplot_build(q)$layout$panel_scales_y[[1L]]
  expect_identical(yl$get_labels(c(0, 0.5, 1)), c("0%", "50%", "100%"))
  expect_equal(ggplot2::ggplot_build(q)$layout$panel_scales_x[[1L]]$get_breaks()[1:3], c(0, 4, 8))
  # a report's own items `+`-ed after it
  r <- p + ggplot2::geom_vline(xintercept = 12)
  expect_true(any(vapply(r$layers, function(l) inherits(l$geom, "GeomVline"), NA)))
})
