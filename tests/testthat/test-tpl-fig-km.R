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
