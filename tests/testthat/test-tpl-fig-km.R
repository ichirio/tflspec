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

test_that("in a study: km as the cumulative form (STF Figure 1's sample) from ADTTE and from ADSL; A = B; PNG and RTF", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  # (ADTTE: its TTDISC made from ADSL)
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(tplkm_ttdisc(adsl)), file.path(d, "adam", "adtte.xpt"))
  .test_study_init(d, adam = "adam", study_id = "KMD-1")
  copy_series_templates(d, series = "tflspec_v1")
  data <- lapply(c(adsl = "adsl", adtte = "adtte"), function(x)
    as.data.frame(haven::read_xpt(file.path(d, "adam", paste0(x, ".xpt")))))
  own <- list(tfl_item("labs", list(caption = "Log-rank test.")))
  # the report definition's sample, its axis's end and step added
  o1 <- tfl_read_output(system.file("extdata", "report-definitions", "stf_f01_km_disc.yml",
                                    package = "tflspec"))
  o1$id <- "F-9-disc"
  o1$template$args <- c(o1$template$args, list(x_max = 52, x_step = 4))
  o1$content <- own
  x <- tplfig_check(o1, d, data)
  txt <- paste(x$a, collapse = "\n")
  expect_match(txt, "filter(PARAMCD == \"TTDISC\")", fixed = TRUE)
  expect_match(txt, "semi_join(", fixed = TRUE)
  expect_false(grepl("days_per_week", txt, fixed = TRUE))
  expect_match(txt, "\"km\",", fixed = TRUE)
  expect_match(txt, "time_unit = \"weeks\"", fixed = TRUE)
  expect_match(txt, "x_max = 52", fixed = TRUE)
  expect_match(txt, "x_step = 4", fixed = TRUE)
  expect_match(txt, "x_label = \"Time (Weeks)\"", fixed = TRUE)
  expect_match(txt, "y_label = \"Cumulative Percentage of Subjects Discontinued\"", fixed = TRUE)
  # (y_label is not the call's last argument: the variant's defaults follow it; the call ends before the item)
  expect_match(txt, "\\) \\+\\s+labs\\(caption = ")
  # (the axis titles' width, the study's figure style's: written)
  expect_match(txt, "axis_title_width = 50", fixed = TRUE)
  expect_match(txt, "labs(caption = \"Log-rank test.\")", fixed = TRUE)
  items <- paste(tfl_content_code(x$ro, template = "items"), collapse = "\n")
  expect_match(items, "ggsurvfit(fit, type = \"risk\"", fixed = TRUE)
  expect_match(items, "geom_errorbar(", fixed = TRUE)
  expect_match(items, "scales::label_percent()", fixed = TRUE)
  expect_match(items, "add_pvalue(", fixed = TRUE)
  # a report's own `plot: add:` follows the template's scales, in the resolved design and the program's call
  o3 <- o1
  o3$id <- "F-9-add"
  o3$plot <- list(add = list(list(fn = "annotate", args = list(geom = "label", x = -Inf, y = -Inf,
                                                              label = "Median 40"))))
  f3 <- file.path(d, "spec", "outputs", "F-9-add.yml")
  tfl_write_output(o3, f3)
  ro3 <- tfl_resolve_output(tfl_read_output(f3), tfl_read_study_spec(d))
  expect_identical(vapply(ro3$plot$add, `[[`, "", "fn"),
                   c("scale_x_continuous", "scale_y_continuous", "annotate"))
  txt3 <- paste(tfl_content_code(ro3), collapse = "
")
  expect_identical(lengths(regmatches(txt3, gregexpr("annotate(", txt3, fixed = TRUE))), 1L)
  expect_false(grepl("scale_y_continuous", txt3, fixed = TRUE))
  expect_false(grepl("plot = list(add", txt3, fixed = TRUE))
  # (the program runs in a fresh environment and draws the build's plot: the
  # template's scales kept, the draft's layer added)
  # (its analysis set's subjects made from the study, as its program does:
  # the subjects part reads the study's files, run in the study)
  st3 <- tfl_read_study_spec(d)
  a3 <- tfl_content_code(ro3, study = st3)
  env3 <- new.env(parent = .fig_pkg_env(c(attr(a3, "libs"), "tflspec")))
  for (n in names(data)) assign(n, data[[n]], envir = env3)
  eval(parse(text = tfl_fig_setup_code()), env3)
  eval(parse(text = tfl_helpers_code()), env3)
  wd <- setwd(d)
  eval(parse(text = a3), env3)
  setwd(wd)
  built <- suppressMessages(tfl_content_run(ro3, data, study = st3))
  expect_identical(vapply(env3$content$layers, function(l) class(l$geom)[1L], ""),
                   vapply(built$layers, function(l) class(l$geom)[1L], ""))
  expect_identical(tplfig_png(env3$content), tplfig_png(built))
  # ADSL: no parameter, the event, the time
  o2 <- tfl_set_report_set(tfl_output("F-9-adsl", "figure", label = "KM",
                   data = list(steps = list(
                     list(step = "read", dataset = "ADSL"),
                     list(step = "filter", expr = "SAFFL == \"Y\""),
                     list(step = "derive", variable = "CNSR",
                          expr = "as.integer(!(EOTSTT == \"DISCONTINUED\"))"))),
                   template = c(list(name = "km"), km_cumulative_args(
                     by = "TRT01A", time = "TRTDURD", time_unit = "weeks"))), "SAF")
  y <- tplfig_check(o2, d, data)
  txt <- paste(y$a, collapse = "\n")
  expect_match(txt, "mutate(CNSR = as.integer(!(EOTSTT == \"DISCONTINUED\")))", fixed = TRUE)
  expect_match(txt, "\"km\",", fixed = TRUE)
  expect_match(txt, "time = TRTDURD", fixed = TRUE)
  expect_match(txt, "by = TRT01A", fixed = TRUE)
  # (the axis titles' width, the study's figure style's: written)
  expect_match(txt, "axis_title_width = 50", fixed = TRUE)
  expect_false(grepl("PARAMCD", txt, fixed = TRUE))
  # the report's whole program's end: its PNG and RTF
  st <- tfl_read_study_spec(d)
  png <- file.path(d, "F-9-disc.png")
  fig <- suppressMessages(tfl_content_run(x$ro, data, study = st))
  ggplot2::ggsave(png, fig, width = 9, height = 6, dpi = 72)
  rtf <- file.path(d, "F-9-disc.rtf")
  suppressMessages(rtfreporter::generate_rtfreport(tfl_report(x$ro, content = fig, study = st), rtf,
                                                   overwrite = TRUE, program = "p.R"))
  expect_gt(file.size(png), 1000)
  expect_true(any(grepl("\\pngblip", readLines(rtf, warn = FALSE), fixed = TRUE)))
})

test_that("the study's figure style: a km parameter's study value, in the call", {
  skip_if_not_installed("ggsurvfit")
  st <- tfl_fig_style()
  st$settings$value[st$settings$key == "censor_shape" & st$settings$type %in% "km"] <- "circle"
  op <- options(tflspec.fig_style = st)
  on.exit(options(op))
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  s <- tfl_read_study_spec(d)
  o <- tfl_output("F-9", "figure",
                  template = c(list(name = "km"), km_survival_args(by = "TRT01A")), data = list(steps = list(list(step = "read", dataset = "ADTTE"), list(step = "param", value = "PFS"))))
  ro <- tfl_resolve_output(o, s)
  tp <- attr(ro, "template")
  expect_true("censor_shape" %in% tp$study)
  expect_identical(tp$args$censor_shape, "circle")
  expect_match(paste(tfl_content_code(ro), collapse = "\n"), "censor_shape = \"circle\"", fixed = TRUE)
  # tflspec's own style: no study value
  options(op)
  tp <- attr(tfl_resolve_output(o, s), "template")
  expect_false("censor_shape" %in% tp$study)
})

test_that("FDA STF Figures 1, 4 and 13: report definitions on km, built in a study (A = B)", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  # (ADTTE: the three parameters, each made from ADSL as TTDISC is)
  want <- c(stf_f01_km_disc = "TTDISC", stf_f04_km_ae_onset = "TTSAE", stf_f13_km_lfu = "TTLFU")
  tt <- do.call(rbind, lapply(unname(want), function(p) {
    x <- tplkm_ttdisc(adsl)
    x$PARAMCD <- p
    x
  }))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(tt), file.path(d, "adam", "adtte.xpt"))
  .test_study_init(d, adam = "adam", study_id = "STF-KM")
  copy_series_templates(d, series = "tflspec_v1")
  data <- lapply(c(adsl = "adsl", adtte = "adtte"), function(x)
    as.data.frame(haven::read_xpt(file.path(d, "adam", paste0(x, ".xpt")))))
  rd <- system.file("extdata", "report-definitions", package = "tflspec")
  for (nm in names(want)) {
    o <- tfl_read_output(file.path(rd, paste0(nm, ".yml")))
    expect_identical(o$template$name, "km", info = nm)
    # the data stage: the report's own steps; the args no data step's
    expect_identical(vapply(o$data$steps, `[[`, "", "step"), c("read", "join", "param"), info = nm)
    expect_identical(o$data$steps[[3L]]$value, want[[nm]], info = nm)
    expect_false(any(c("param", "population", "data", "where") %in% names(o$template$args)), info = nm)
    x <- tplfig_check(o, d, data)
    txt <- paste(x$a, collapse = "\n")
    expect_match(txt, sprintf("filter(PARAMCD == \"%s\")", want[[nm]]), fixed = TRUE, info = nm)
    expect_match(txt, "semi_join(", fixed = TRUE, info = nm)
    expect_match(txt, "\"km\",", fixed = TRUE, info = nm)
    expect_match(txt, "time_unit = \"weeks\"", fixed = TRUE, info = nm)
    expect_true(attr(x$ro, "template")$ok, info = nm)
    expect_identical(x$ro$plot$y_label, o$template$args$y_label, info = nm)
    expect_match(o$template$args$y_label, "^Cumulative Percentage of Subjects", info = nm)
  }
})

test_that("km keeps the data stage as arguments", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  s <- tfl_read_study_spec(d)
  # the layout km keeps them as arguments
  o <- tfl_output("F-9", "figure",
                  template = list(name = "km", by = "TRT01A", param = "PFS"))
  expect_true(attr(tfl_resolve_output(o, s), "template")$ok)
})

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
