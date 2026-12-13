# The series template km_1: a KM figure whose content is ggsurvfit's
# cards (the code SPEC form), its data two data rows (spec 2-7, #1156).
# Fictional data only.

kmc_study <- list(settings = list())

kmc_report <- function(...) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/km_1",
               "  by: TRT01P", "  param: OS", ...), f)
  .series_read_yaml(f)
}

kmc_fns <- function(o) vapply(o$content, function(it) .schema_fn_name(it$fn), "")

kmc_rows <- function(o) stats::setNames(o$data, vapply(o$data, `[[`, "", "id"))

test_that("km_1 resolves: its data two rows filled in, its content the cards", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_s3_class(o, "tfl_output")
  expect_identical(o$kind, "figure")
  expect_null(o$figure)
  # (the rows are its analysis data, with no analyses: its program makes them)
  expect_null(o$analysis$analyses)
  r <- kmc_rows(o)
  expect_identical(names(r), c("adsl_sub", "adtte_sub"))
  # (the analysis set on the subjects' row, the series' efficacy set)
  expect_identical(r$adsl_sub$population, "FAS")
  expect_null(r$adsl_sub$where)
  expect_identical(r$adtte_sub$subjects_in, "adsl_sub")
  expect_identical(r$adtte_sub$add, "TRT01P")
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\"")
  expect_identical(as.character(r$adtte_sub$then), "tte_time(\"months\")")
  expect_identical(kmc_fns(o), c("ggsurvfit", "add_censor_mark", "scale_colour_tfl", "scale_fill_tfl",
                                 "scale_y_continuous", "coord_cartesian", "labs", "theme_tfl", "theme",
                                 "add_risktable", "rtfplot"))
  # each card passes the schema (the fit and the figure style's values as R)
  for (it in o$content) expect_identical(nrow(tfl_schema_check(it)), 0L, info = it$fn)
  # no R in derive: the template's derive: holds no !r (spec 6-8-6)
  d <- .series_read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "km_1.yml"))$derive
  expect_false(any(rapply(d, function(x) inherits(x, "tfl_r"), how = "unlist")))
  # the parameter: not required, OS by default (C5), a report's own value;
  # none (!unset) is no KM: it stops
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  by: TRT01P"), f)
  o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
  expect_identical(as.character(kmc_rows(o)$adtte_sub$where), "PARAMCD == \"OS\"")
  expect_identical(attr(o, "origins")[["param"]], "template")
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  by: TRT01P", "  param: PFS"), f)
  o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
  expect_identical(as.character(kmc_rows(o)$adtte_sub$where), "PARAMCD == \"PFS\"")
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  by: TRT01P", "  param: !unset"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study),
               paste0("tfl_template_resolve(): tflspec_v1/km_1's param cannot be none (!unset): ",
                      "the template needs a value (unset: stop). Leave param out for the template's ",
                      "default, or give a value."), fixed = TRUE)
})

test_that("km_1's filters: where on adtte_sub after the parameter, subject_where on adsl_sub (canon 12-07)", {
  r <- kmc_rows(tfl_template_resolve(kmc_report("  where: !r AGEGR1 == \"<65\"",
                                                "  subject_where: !r SEX == \"F\""), study = kmc_study))
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\" & (AGEGR1 == \"<65\")")
  expect_s3_class(r$adtte_sub$where, "tfl_r")
  expect_identical(as.character(r$adsl_sub$where), "SEX == \"F\"")
  # a report's data row of the same id adds to the template's
  rep <- kmc_report()
  rep$data <- list(list(id = "adtte_sub", arrange = list("USUBJID")))
  r <- kmc_rows(tfl_template_resolve(rep, study = kmc_study))
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\"")
  expect_identical(unlist(r$adtte_sub$arrange), "USUBJID")
})

test_that("km_1' program is the card chain, ggsurvfit() + ... + add_risktable()", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  code <- tfl_content_code(o)
  flat <- function(x) gsub("\\s+\\)", ")", gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(x, collapse = "\n"))))
  expect_true(grepl(paste0("content <- ggsurvfit(x = survfit2(Surv(AVAL, CNSR == 0) ~ TRT01P, ",
                           "data = adtte_sub, conf.type = \"log-log\", conf.int = 0.95), ",
                           "type = \"survival\", linewidth = tfl_num(\"line_width\", \"km\")) +"),
                    flat(code), fixed = TRUE))
  expect_false(any(grepl("FASFL", code, fixed = TRUE)))
  expect_true(grepl(paste0("add_censor_mark(shape = tfl_setting(\"censor_shape\", \"km\"), ",
                           "size = tfl_num(\"censor_size\", \"km\"), stroke = tfl_num(\"censor_stroke\", \"km\")) +"),
                    flat(code), fixed = TRUE))
  expect_true(grepl("add_risktable(risktable_stats = \"n.risk\"", flat(code), fixed = TRUE))
  expect_true(grepl("Number at Risk", flat(code), fixed = TRUE))
  expect_true(any(grepl("labs(x = \"Time (Months)\", y = \"Survival Probability\")", code, fixed = TRUE)))
  expect_true(any(grepl("legend.position = \"bottom\"", code, fixed = TRUE)))
  expect_false(any(grepl("legend.background", code, fixed = TRUE)))
  expect_no_error(parse(text = code, keep.source = FALSE))
  # risktable: false drops the card; x_breaks set the axis and the risk table's times
  o2 <- tfl_template_resolve(kmc_report("  risktable: false",
                                        "  x_breaks: [0, 6, 12]", "  legend_position: inside"),
                             study = kmc_study)
  expect_false("add_risktable" %in% kmc_fns(o2))
  expect_true("scale_x_continuous" %in% kmc_fns(o2))
  code2 <- tfl_content_code(o2)
  expect_false(any(grepl("add_risktable", code2, fixed = TRUE)))
  expect_true(any(grepl("scale_x_continuous(breaks = c(0, 6, 12))", code2, fixed = TRUE)))
  expect_true(any(grepl("legend.position = \"inside\"", code2, fixed = TRUE)))
  expect_true(any(grepl("legend.background = element_rect(", code2, fixed = TRUE)))
  o3 <- tfl_template_resolve(kmc_report("  time_unit: days", "  x_breaks: [0, 100, 200]"),
                             study = kmc_study)
  code3 <- tfl_content_code(o3)
  expect_true(grepl("times = c(0, 100, 200)", flat(code3), fixed = TRUE))
  expect_false(any(grepl("30.4375", code3, fixed = TRUE)))
  expect_true(any(grepl("Time (Days)", code3, fixed = TRUE)))
})

test_that("km_1' x label follows each of the four time units", {
  for (u in c("days", "weeks", "months", "years")) {
    o <- tfl_template_resolve(kmc_report(paste0("  time_unit: ", u)), study = kmc_study)
    code <- tfl_content_code(o)
    expect_true(any(grepl(paste0("Time (", tools::toTitleCase(u), ")"), code, fixed = TRUE)), info = u)
  }
})

test_that("km_1' set: the argument population -- its default, a value, the report's row (A2)", {
  # the default: the series' efficacy set, an argument as any other
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_identical(kmc_rows(o)$adsl_sub$population, "FAS")
  expect_identical(attr(o, "args")$population, "FAS")
  expect_identical(attr(o, "origins")[["population"]], "series")
  # a value given as the template's argument
  o <- tfl_template_resolve(kmc_report("  population: SAF"), study = kmc_study)
  expect_identical(kmc_rows(o)$adsl_sub$population, "SAF")
  expect_identical(attr(o, "origins")[["population"]], "report")
  # the report's own adsl_sub row
  rep <- kmc_report()
  rep$data <- list(list(id = "adsl_sub", population = "SAF"))
  o <- tfl_template_resolve(rep, study = kmc_study)
  expect_identical(kmc_rows(o)$adsl_sub$population, "SAF")
})

test_that("km_1' figure builds on the package's sample data", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  skip_if_not_installed("haven")
  adam <- tfl_example_adam()
  data <- stats::setNames(adam, tolower(names(adam)))
  param <- unique(adam$ADTTE$PARAMCD)[1L]
  # the study of the sample data (its sets: ADSL's flags, FAS among them):
  # the report's analysis set (the series' FAS) has its subjects made from
  # it, as its program does (canon 11-15); tfl_content_run() is given it
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("ADSL", "ADTTE")) {
    haven::write_xpt(.ai_chr(adam[[x]]), file.path(d, "adam", paste0(tolower(x), ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "KMC-1")
  copy_init_series(d)
  st <- tfl_read_study_spec(d)
  # (the number at risk on, the default, and off: each builds)
  states <- list(character(), c("  risktable: false"),
                 c("  legend_position: inside", "  conf_band: pointwise", "  median_line: true"),
                 c("  conf_type: plain"))
  for (extra in states) {
    f <- tempfile(fileext = ".yml")
    writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
                 "  by: TRT01P", paste0("  param: ", param), extra), f)
    o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
    unlink(f)
    expect_identical(kmc_rows(o)$adsl_sub$population, "FAS")
    risk_on <- !any(grepl("risktable: false", extra, fixed = TRUE))
    expect_identical(any(grepl("add_risktable", tfl_content_code(o), fixed = TRUE)), risk_on)
    p <- suppressWarnings(suppressMessages(tfl_content_run(o, data, study = st)))
    expect_true(inherits(p, "ggplot") || inherits(p, "ggsurvfit"))
    expect_no_error(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))))
  }
})

# ---- km_1's parameters: each one's effect on the program
test_that("km_1 with the defaults writes the cards in this order", {
  code <- tfl_content_code(tfl_template_resolve(kmc_report(), study = kmc_study))
  at <- function(pat) grep(pat, code, fixed = TRUE)[1L]
  pos <- c(at("ggsurvfit("), at("add_censor_mark("), at("scale_colour_tfl("), at("scale_fill_tfl("),
           at("scale_y_continuous("), at("coord_cartesian("), at("labs("), at("theme_tfl("),
           at("legend.position"), at("add_risktable("))
  expect_false(anyNA(pos))
  expect_identical(pos, sort(pos))
  for (gone in c("add_confidence_interval", "add_quantile", "scale_colour_manual", "scale_linetype_manual",
                 "linetype_aes", "scale_x_continuous", "legend.background", "legend.title")) {
    expect_false(any(grepl(gone, code, fixed = TRUE)), info = gone)
  }
  # (conf_type not given: the series' conf_type, log-log)
  expect_true(any(grepl("conf.type = \"log-log\"", code, fixed = TRUE)))
})

test_that("km_1's analysis params reach the fit; the data params its rows", {
  code <- function(...) tfl_content_code(tfl_template_resolve(kmc_report(...), study = kmc_study))
  has <- function(x, pat) any(grepl(pat, x, fixed = TRUE))
  x <- code("  time: ADY", "  censor: PARAMN", "  conf_level: 0.9", "  conf_type: plain")
  expect_true(has(x, "Surv(ADY, PARAMN == 0) ~ TRT01P"))
  expect_true(has(x, "conf.int = 0.9"))
  expect_true(has(x, "conf.type = \"plain\""))
  expect_false(has(x, "log-log"))
  r <- kmc_rows(tfl_template_resolve(kmc_report("  time_unit: years"), study = kmc_study))
  expect_identical(as.character(r$adtte_sub$then), "tte_time(\"years\")")
  # the series' conf_type: a study's copy changes it
  root <- withr::local_tempdir()
  st <- file.path(root, "STUDY-K")
  dir.create(st)
  write_study_yml(st, c("study_id: STUDY-K"))
  copy_series_templates(st, "tflspec_v1/km_1")
  set_series_values(st, "tflspec_v1", list(conf_type = "plain"))
  expect_true(has(tfl_content_code(tfl_template_resolve(kmc_report(), study = st), study = st),
                  "conf.type = \"plain\""))
})

test_that("km_1's content params make, or drop, their cards", {
  code <- function(...) {
    a <- c(...)
    tfl_content_code(tfl_template_resolve(kmc_report(if (length(a)) a), study = kmc_study))
  }
  has <- function(x, pat) {
    grepl(pat, gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(x, collapse = "\n"))), fixed = TRUE)
  }
  expect_true(has(code("  y_type: risk"), "type = \"risk\""))
  expect_true(has(code("  y_type: risk"), "Cumulative Probability"))
  expect_true(has(code("  y_label: Probability of event"), "Probability of event"))
  expect_true(has(code("  x_label: Months since randomisation"), "Months since randomisation"))
  # colours: a manual scale, and no palette; linetypes: a linetype scale and linetype_aes
  x <- code("  colours: {Drug A: '#0072B2', Drug B: '#D55E00'}")
  expect_true(has(x, "scale_colour_manual("))
  expect_true(has(x, "#0072B2"))
  expect_false(has(x, "scale_colour_tfl("))
  x <- code("  linetypes: {Drug A: solid, Drug B: dashed}")
  expect_true(has(x, "scale_linetype_manual("))
  expect_true(has(x, "linetype_aes = TRUE"))
  # the censor marks, the median line, the band
  expect_false(has(code("  censor_mark: false"), "add_censor_mark"))
  expect_true(has(code("  median_line: true"), "add_quantile(y_value = 0.5"))
  expect_true(has(code("  conf_band: pointwise"), "add_confidence_interval("))
  expect_false(has(code("  conf_band: none"), "add_confidence_interval"))
  # the axis, the legend (its box a card of its own, inside only; no title
  # unless given: labs() without colour, ggsurvfit's none)
  expect_true(has(code("  x_breaks: [0, 12, 24]"), "scale_x_continuous(breaks = c(0, 12, 24))"))
  x <- code("  legend_position: inside", "  legend_inside: bottom_left")
  expect_true(has(x, "c(0.02, 0.02)"))
  expect_true(has(x, "c(0, 0)"))
  expect_true(has(x, "legend.background = element_rect("))
  expect_true(has(code("  legend_position: none"), "legend.position = \"none\""))
  expect_true(has(code("  legend_title: Arm"), "colour = \"Arm\""))
  expect_false(has(code(), "colour = "))
  # the number at risk
  x <- code("  risktable_stats: [n.risk, cum.event]", "  risktable_labels: {n.risk: At risk, cum.event: Events}")
  expect_true(has(x, "cum.event"))
  expect_true(has(x, "At risk"))
  expect_false(has(code("  risktable: false"), "add_risktable"))
  # every card passes the schema, the optional ones on
  o <- tfl_template_resolve(kmc_report("  conf_band: pointwise", "  median_line: true",
                                       "  linetypes: {A: solid}", "  colours: {A: red}",
                                       "  legend_position: inside"),
                            study = kmc_study)
  for (it in o$content) expect_identical(nrow(tfl_schema_check(it)), 0L, info = it$fn)
})

test_that("km_1 reads the series' value for the risk table's headings", {
  expect_identical(tfl_series_read("tflspec_v1")$values$risktable_labels, list(n.risk = "Number at Risk"))
})

test_that("km_1's look is the figure style's km rows, read by the program (canon 12-07)", {
  v <- tfl_series_read("tflspec_v1")$values
  expect_length(intersect(names(v), c("line_width", "censor_shape", "censor_size", "risk_text_size",
                                      "sd_missing")), 0L)
  flat <- function(x) gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(x, collapse = "\n")))
  code <- flat(tfl_content_code(tfl_template_resolve(kmc_report(), study = kmc_study)))
  expect_true(grepl("size = tfl_num(\"risk_text_size\", \"km\")", code, fixed = TRUE))
  expect_true(grepl("linewidth = tfl_num(\"line_width\", \"km\")", code, fixed = TRUE))
  # (the rows the program's setup writes, the one place to change them)
  s <- tfl_fig_style()$settings
  expect_identical(s$value[s$type %in% "km" & s$key == "risk_text_size"], "3.5")
  env <- new.env()
  eval(parse(text = tfl_fig_setup_code()), env)
  expect_identical(env$tfl_num("censor_size", "km"), 3)
  expect_identical(env$tfl_num("line_width", "km"), 0.3)
  expect_identical(env$tfl_setting("censor_shape", "km"), "plus")
})

# ---- km_1's summary table (SR0162, SR0937-SR0941)
kms_analyses <- function(o) vapply(o$ard$analyses %||% list(), function(a) a$id, "")

test_that("SR0937 km_1's summary is off by default: no card, no analysis rows", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_false("tfl_km_summary" %in% kmc_fns(o))
  expect_length(kms_analyses(o), 0L)
  expect_identical(as.character(kmc_rows(o)$adtte_sub$then), "tte_time(\"months\")")
  expect_identical(attr(o, "args")$summary_position, "top_right")
  expect_identical(tfl_series_read("tflspec_v1")$values$summary_labels$median_ci, "Median (95% CI)")
})

test_that("SR0938 SR0162 summary_stats places the card and its rows: COX for hr, LOGRANK for pvalue", {
  o <- tfl_template_resolve(kmc_report("  summary_stats: [n, events, median_ci]"), study = kmc_study)
  expect_identical(kms_analyses(o), c("KM", "EVENTS"))
  expect_true("tfl_km_summary" %in% kmc_fns(o))
  # the card comes before the number at risk; every card passes the schema
  expect_lt(match("tfl_km_summary", kmc_fns(o)), match("add_risktable", kmc_fns(o)))
  for (it in o$content) expect_identical(nrow(tfl_schema_check(it)), 0L, info = it$fn)
  # (no comparison: the records' steps are the time only)
  expect_identical(as.character(kmc_rows(o)$adtte_sub$then), "tte_time(\"months\")")
  o <- tfl_template_resolve(kmc_report("  summary_stats: [n, hr_ci]"), study = kmc_study)
  expect_identical(kms_analyses(o), c("KM", "EVENTS", "COX"))
  expect_true(grepl("tfl_check_groups(\"TRT01P\"", as.character(kmc_rows(o)$adtte_sub$then), fixed = TRUE))
  o <- tfl_template_resolve(kmc_report("  summary_stats: [hr]"), study = kmc_study)
  expect_identical(kms_analyses(o), c("KM", "EVENTS", "COX"))
  o <- tfl_template_resolve(kmc_report("  summary_stats: [median, pvalue]", "  summary_position: bottom_left"),
                            study = kmc_study)
  expect_identical(kms_analyses(o), c("KM", "EVENTS", "LOGRANK"))
  flat <- gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(tfl_content_code(o), collapse = " ")))
  expect_true(grepl("tfl_km_summary(ard = ard, stats = c(\"median\", \"pvalue\")", flat, fixed = TRUE))
  expect_true(grepl("position = \"bottom_left\"", flat, fixed = TRUE))
})

test_that("SR0941 tfl_km_summary(): the digits, NE, <0.0001, and the rows' order", {
  skip_if_not_installed("cards")
  row <- function(id, g, var, lev, stat, val) {
    tibble::tibble(analysis_id = id, group1 = if (is.na(g)) NA_character_ else "ARM",
                   group1_level = list(g), variable = var, variable_level = list(lev),
                   stat_name = stat, stat = list(val), error = list(NULL))
  }
  ard <- rbind(
    row("KM", "A", "prob", 0.5, "estimate", 12.345), row("KM", "A", "prob", 0.5, "conf.low", 8.04),
    row("KM", "A", "prob", 0.5, "conf.high", NA), row("KM", "B", "prob", 0.5, "estimate", NA),
    row("KM", "B", "prob", 0.5, "conf.low", 20), row("KM", "B", "prob", 0.5, "conf.high", NA),
    row("EVENTS", "A", "CNSR", 0, "n", 5), row("EVENTS", "A", "CNSR", 0, "N", 10),
    row("EVENTS", "B", "CNSR", 0, "n", 3), row("EVENTS", "B", "CNSR", 0, "N", 9),
    row("COX", NA, "ARM", "B", "estimate", 0.4567), row("COX", NA, "ARM", "B", "conf.low", 0.123),
    row("COX", NA, "ARM", "B", "conf.high", 1.5), row("LOGRANK", NA, "ARM", NULL, "p.value", 0.00001))
  r <- tflspec:::.kms_rows(ard, c("n", "events", "median_ci", "hr_ci", "pvalue"),
                           list(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK"),
                           tflspec:::.kms_labels)
  expect_identical(r[[1L]], c("", "N", "Events", "Median (95% CI)"))
  expect_identical(r[[2L]], c("A", "10", "5", "12.3 (8.0, NE)"))
  expect_identical(r[[3L]], c("B", "9", "3", "NE (20.0, NE)"))
  expect_identical(r[[4L]], c("HR (95% CI), B vs A", "0.46 (0.12, 1.50)", "", ""))
  expect_identical(r[[5L]], c("p-value", "<0.0001", "", ""))
  expect_identical(tflspec:::.kms_p(0.12345), "0.1235")
  l <- tfl_km_summary(ard, stats = c("n", "pvalue"), labels = list(n = "Subjects"), position = "bottom_left")
  expect_s3_class(l, "LayerInstance")
  expect_error(tfl_km_summary(ard, stats = "censored"), "takes n, events")
  expect_error(tfl_km_summary(ard[ard$group1_level %in% "A" | ard$analysis_id == "LOGRANK", ],
                              stats = c("n", "pvalue")),
               "pvalue compare the groups.*take pvalue out of summary_stats")
})

test_that("SR0940 tfl_check_groups(): the data as they are, or a stop that says why", {
  d <- data.frame(ARM = c("A", "B", NA))
  expect_identical(tfl_check_groups(d, "ARM"), d)
  expect_error(tfl_check_groups(d[c(1, 3), , drop = FALSE], "ARM", why = "Take hr out."),
               "the data have 1 group of ARM \\(A\\); 2 or more are needed. Take hr out.")
  expect_error(tfl_check_groups(d, "NOPE"), "`by` is the name of a column")
})

# a study of the package's sample data (SAMPLE-01's ADSL and ADTTE) with the
# package's own tflspec_v1, and one report F-9 of km_1 with `extra` lines:
# its resolved report, its ARD and the figure
kms_build <- function(extra, env = parent.frame()) {
  adam <- tfl_example_adam()
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  for (x in c("ADSL", "ADTTE")) {
    haven::write_xpt(.ai_chr(adam[[x]]), file.path(d, "adam", paste0(tolower(x), ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SAMPLE-01")
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE, recursive = TRUE)
  writeLines(c("id: F-9", "kind: figure", "label: KM", "template:", "  name: tflspec_v1/km_1",
               "  param: OS", extra), file.path(d, "spec", "outputs", "F-9.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, d, output_id = "F-9", save = FALSE))
  list(dir = d, study = st, ard = ard, adam = adam)
}

test_that("SR0162 SR0937 SR0939 km_1's summary on SAMPLE-01: 2 groups, the numbers the ARD's", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  b <- kms_build(c("  by: TRT01P", "  summary_stats: [n, events, median_ci, hr_ci, pvalue]"))
  expect_setequal(unique(b$ard$analysis_id), c("KM", "EVENTS", "COX", "LOGRANK"))
  r <- tflspec:::.kms_rows(b$ard, c("n", "events", "median_ci", "hr_ci", "pvalue"),
                           list(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK"),
                           tflspec:::.kms_labels)
  expect_identical(vapply(r, `[[`, "", 1L)[-1L],
                   c("Drug A", "Drug B", "HR (95% CI), Drug B vs Drug A", "p-value"))
  # the median's interval is the curve's: the same conf_type and level as survfit2
  # (log-log, the series' default)
  data <- stats::setNames(b$adam, tolower(names(b$adam)))
  o <- tfl_read_outputs(b$dir)[["F-9"]]
  adtte <- merge(b$adam$ADTTE[b$adam$ADTTE$PARAMCD == "OS", setdiff(names(b$adam$ADTTE), "TRT01P")],
                 b$adam$ADSL[b$adam$ADSL$FASFL == "Y", c("USUBJID", "TRT01P")], by = "USUBJID")
  adtte$AVAL <- adtte$AVAL / 30.4375
  fit <- survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ TRT01P, data = adtte,
                           conf.type = "log-log", conf.int = 0.95)
  q <- stats::quantile(fit, probs = 0.5)
  km <- b$ard[b$ard$analysis_id == "KM", ]
  num <- function(g, s) as.numeric(unlist(km$stat[unlist(km$group1_level) == g & km$stat_name == s]))
  expect_equal(num("Drug A", "estimate"), unname(q$quantile[1L, 1L]), tolerance = 1e-6)
  expect_equal(num("Drug A", "conf.low"), unname(q$lower[1L, 1L]), tolerance = 1e-6)
  expect_equal(num("Drug B", "conf.low"), unname(q$lower[2L, 1L]), tolerance = 1e-6)
  # the figure builds with the table
  p <- suppressWarnings(suppressMessages(tfl_content_run(o, c(data, list(ard = b$ard)), study = b$study)))
  expect_true(inherits(p, "ggplot"))
  expect_no_error(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))))
})

test_that("SR0940 km_1's summary on SAMPLE-01, 1 group: per group only builds; a comparison stops", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx")) skip_if_not_installed(p)
  b <- kms_build(c("  by: STUDYID", "  summary_stats: [n, events, median_ci]"))
  expect_setequal(unique(b$ard$analysis_id), c("KM", "EVENTS"))
  r <- tflspec:::.kms_rows(b$ard, c("n", "events", "median_ci"),
                           list(km = "KM", events = "EVENTS"), tflspec:::.kms_labels)
  expect_length(r, 2L)
  for (s in c("hr_ci", "pvalue")) {
    expect_error(suppressMessages(kms_build(c("  by: STUDYID", paste0("  summary_stats: [n, ", s, "]")))),
                 "1 group of STUDYID.*take them out of summary_stats", info = s)
  }
})

# a study of the package's sample data with one km_1 report F-9 and its
# `extra` lines; tfl_check_spec()'s rows of that report
kmc_check <- function(extra, env = parent.frame()) {
  adam <- tfl_example_adam()
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  for (x in c("ADSL", "ADTTE")) {
    haven::write_xpt(.ai_chr(adam[[x]]), file.path(d, "adam", paste0(tolower(x), ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SAMPLE-01")
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("id: F-9", "kind: figure", "label: KM", "template:", "  name: tflspec_v1/km_1",
               "  param: OS", "  by: TRT01P", extra), file.path(d, "spec", "outputs", "F-9.yml"))
  suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
}

test_that("SR0424 SR0988 km_1's conf_level against its analyses' conf.level (ard_arg:)", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  # (the declaration: km_1's conf_level is the ARD's conf.level)
  def <- tflspec:::.tpl_def("tflspec_v1/km_1")
  expect_identical(def$params$conf_level$ard_arg, "conf.level")
  # the levels equal: COX takes conf_level, no row
  p <- kmc_check(c("  conf_level: 0.9", "  summary_stats: [median_ci, hr_ci]"))
  expect_false(any(grepl("conf.level", p$item, fixed = TRUE)))
  o <- tfl_template_resolve(kmc_report("  conf_level: 0.9", "  summary_stats: [hr_ci]"),
                            study = kmc_study)
  cox <- Filter(function(a) identical(a$id, "COX"), o$ard$analyses)[[1L]]
  expect_match(as.character(cox$args), "conf.level = 0.9", fixed = TRUE)
  # the levels differ: the report's COX row at 0.95 (written), a warning
  p <- kmc_check(c("  conf_level: 0.9", "  summary_stats: [median_ci, hr_ci]",
                   "analysis:", "  - id: COX",
                   "    args: !r 'formula = survival::Surv(AVAL, CNSR == 0) ~ TRT01P, method = \"coxph\", package = \"survival\", exponentiate = TRUE, conf.level = 0.95'"))
  w <- p[p$item == "COX$conf.level", , drop = FALSE]
  expect_identical(nrow(w), 1L)
  expect_identical(w$level, "warning")
  expect_identical(w$output_id, "F-9")
  expect_match(w$message, "`conf_level` 0.9, and the analysis COX computes `conf.level` at 0.95", fixed = TRUE)
  # not written: the function's default (ard_regression() passes 0.95 on)
  p <- kmc_check(c("  conf_level: 0.9", "  summary_stats: [hr_ci]",
                   "analysis:", "  - id: COX",
                   "    args: !r 'formula = survival::Surv(AVAL, CNSR == 0) ~ TRT01P, method = \"coxph\", package = \"survival\"'"))
  w <- p[p$item == "COX$conf.level", , drop = FALSE]
  expect_identical(w$level, "warning")
  expect_match(w$message, "ard_regression()'s default", fixed = TRUE)
})

test_that("SR0823 km_1 without by is an error naming the template and the argument", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/km_1"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study),
               "tflspec_v1/km_1 needs by", fixed = TRUE)
})
