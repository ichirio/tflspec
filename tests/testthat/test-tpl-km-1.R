# The series template km_1: a KM figure whose content is ggsurvfit's
# cards (the code SPEC form), its data the figure's steps.  Fictional data
# only.

kmc_study <- list(settings = list())

kmc_report <- function(...) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/km_1",
               "  data:", "    by: TRT01P", "    param: OS", ...), f)
  .series_read_yaml(f)
}

kmc_fns <- function(o) vapply(o$content, function(it) .schema_fn_name(it$fn), "")

test_that("km_1 resolves: its data the figure's steps filled in, its content the cards", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_s3_class(o, "tfl_output")
  expect_identical(o$kind, "figure")
  expect_null(o$figure)
  expect_null(o$ard)
  steps <- o$data$steps
  # (the analysis set is the data's, the series' efficacy set: no step keeps it)
  expect_identical(o$data$population, "FAS")
  expect_identical(vapply(steps, `[[`, "", "step"), c("read", "param", "time_unit", "survfit"))
  expect_identical(steps[[2L]]$value, "OS")
  expect_identical(steps[[4L]]$by, "TRT01P")
  expect_identical(steps[[3L]]$variable, "AVAL")
  expect_identical(steps[[3L]]$unit, "months")
  expect_identical(kmc_fns(o), c("ggsurvfit", "add_censor_mark", "scale_colour_tfl", "scale_fill_tfl",
                                 "scale_y_continuous", "coord_cartesian", "labs", "theme_tfl", "theme",
                                 "add_risktable"))
  # each card passes the schema
  for (it in o$content) expect_identical(nrow(tfl_schema_check(it)), 0L, info = it$fn)
  # a report's own data rows have no place beside the steps
  bad <- kmc_report()
  bad$data <- list(list(id = "adsl_sub", from = "ADSL"))
  expect_error(tfl_template_resolve(bad, study = kmc_study), "a report adds no data rows")
  # the parameter: not required, OS by default (C5), a report's own value;
  # none (!unset) is no KM: it stops
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  data:", "    by: TRT01P"), f)
  o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
  expect_identical(o$data$steps[[2L]]$step, "param")
  expect_identical(o$data$steps[[2L]]$value, "OS")
  expect_identical(attr(o, "origins")[["param"]], "template")
  expect_true(any(grepl("filter(PARAMCD == \"OS\")", tfl_content_code(o), fixed = TRUE)))
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  data:", "    by: TRT01P", "    param: PFS"), f)
  o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
  expect_identical(o$data$steps[[2L]]$value, "PFS")
  code <- tfl_content_code(o)
  expect_true(any(grepl("filter(PARAMCD == \"PFS\")", code, fixed = TRUE)))
  expect_false(any(grepl("\"OS\"", code, fixed = TRUE)))
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  data:", "    by: TRT01P", "    param: !unset"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study),
               paste0("tfl_template_resolve(): tflspec_v1/km_1's param cannot be none (!unset): ",
                      "the template needs a value (unset: stop). Leave param out for the template's ",
                      "default, or give a value."), fixed = TRUE)
})

test_that("km_1' program is the card chain, ggsurvfit() + ... + add_risktable()", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  code <- tfl_content_code(o)
  expect_true(any(grepl("fit <- survfit2(Surv(AVAL, CNSR == 0) ~ TRT01P", code, fixed = TRUE)))
  expect_true(any(grepl("filter(PARAMCD == \"OS\")", code, fixed = TRUE)))
  expect_false(any(grepl("FASFL", code, fixed = TRUE)))
  expect_true(any(grepl("tte_time(\"months\")", code, fixed = TRUE)))
  expect_true(any(grepl("content <- ggsurvfit(x = fit, type = \"survival\", linewidth = 0.3) +",
                        code, fixed = TRUE)))
  expect_true(any(code == "  add_censor_mark(shape = 3, size = 3, stroke = 0.6) +"))
  flat <- function(x) gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(x, collapse = "\n")))
  expect_true(grepl("add_risktable(risktable_stats = \"n.risk\"", flat(code), fixed = TRUE))
  expect_true(grepl("Number at Risk", flat(code), fixed = TRUE))
  expect_true(any(grepl("labs(x = \"Time (Months)\", y = \"Survival Probability\")", code, fixed = TRUE)))
  expect_true(any(grepl("legend.position = \"bottom\"", code, fixed = TRUE)))
  expect_false(any(grepl("legend.background", code, fixed = TRUE)))
  expect_no_error(parse(text = code, keep.source = FALSE))
  # risktable: false drops the card; x_breaks set the axis and the risk table's times
  o2 <- tfl_template_resolve(kmc_report("  content:", "    risktable: false",
                                        "    x_breaks: [0, 6, 12]", "    legend_position: inside"),
                             study = kmc_study)
  expect_false("add_risktable" %in% kmc_fns(o2))
  expect_true("scale_x_continuous" %in% kmc_fns(o2))
  code2 <- tfl_content_code(o2)
  expect_false(any(grepl("add_risktable", code2, fixed = TRUE)))
  expect_true(any(grepl("scale_x_continuous(breaks = c(0, 6, 12))", code2, fixed = TRUE)))
  expect_true(any(grepl("legend.position = \"inside\"", code2, fixed = TRUE)))
  expect_true(any(grepl("legend.background = element_rect(", code2, fixed = TRUE)))
  o3 <- tfl_template_resolve(kmc_report("    time_unit: days", "  content:", "    x_breaks: [0, 100, 200]"),
                             study = kmc_study)
  code3 <- tfl_content_code(o3)
  expect_true(grepl("times = c(0, 100, 200)", flat(code3), fixed = TRUE))
  expect_true(any(grepl("tte_time(\"days\")", code3, fixed = TRUE)))
  expect_false(any(grepl("30.4375", code3, fixed = TRUE)))
  expect_true(any(grepl("Time (Days)", code3, fixed = TRUE)))
})

test_that("km_1' x label follows each of the four time units", {
  for (u in c("days", "weeks", "months", "years")) {
    o <- tfl_template_resolve(kmc_report(paste0("    time_unit: ", u)), study = kmc_study)
    code <- tfl_content_code(o)
    expect_true(any(grepl(paste0("Time (", tools::toTitleCase(u), ")"), code, fixed = TRUE)), info = u)
  }
})

test_that("km_1' set is its data's: the records joined to the set's subjects, no flag step (A2)", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_identical(.report_set(o), "FAS")
  # the subjects as the report program makes them, from a study's
  # populations (.fig_subjects_part()), and the program's read of ADTTE
  # joined to them, as every A2 figure's
  x <- tfl_ard_spec(list(
    datasets = data.frame(dataset = c("ADSL", "ADTTE"), path = c("adsl.rds", "adtte.rds")),
    populations = data.frame(population_id = c("FAS", "SAF"), dataset = "ADSL",
                             where = c("FASFL == \"Y\"", "SAFFL == \"Y\"")),
    analyses = data.frame(output_id = "T-1", analysis_id = "A1", method = "categorical",
                          dataset = "ADSL", population_id = "SAF", by = "TRT01A",
                          variables = "SEX")))
  sj <- .fig_subjects_part(x, "F-9", .report_set(o))
  expect_identical(sj$subjects$object, "adsl_sub")
  expect_match(paste(unlist(sj$code), collapse = "\n"), "FASFL == \"Y\"", fixed = TRUE)
  r <- .fig_steps_code(o$data$steps, subjects = sj$subjects)
  # (one line, however the writer breaks a long call: no space after a "(")
  txt <- gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(unlist(r$code), collapse = "\n")))
  expect_match(txt, "inner_join(select(adsl_sub, USUBJID), by = \"USUBJID\"", fixed = TRUE)
  expect_false(grepl("FASFL", txt, fixed = TRUE))
})

test_that("km_1' set: the argument population -- its default, a value, the report's data map (A2)", {
  # the default: the series' efficacy set, an argument as any other
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_identical(o$data$population, "FAS")
  expect_identical(attr(o, "args")$population, "FAS")
  expect_identical(attr(o, "origins")[["population"]], "series")
  # a value given as the template's argument
  o <- tfl_template_resolve(kmc_report("    population: SAF"), study = kmc_study)
  expect_identical(o$data$population, "SAF")
  expect_identical(attr(o, "origins")[["population"]], "report")
  # the canon's place, the report's data map: the argument's value
  rep <- kmc_report()
  rep$data <- list(population = "SAF")
  o <- tfl_template_resolve(rep, study = kmc_study)
  expect_identical(o$data$population, "SAF")
  expect_identical(.report_set(o), "SAF")
  expect_identical(attr(o, "origins")[["population"]], "report")
  # `common: population` (until it goes): the same
  rep <- kmc_report()
  rep$common <- list(population = "SAF")
  expect_identical(tfl_template_resolve(rep, study = kmc_study)$data$population, "SAF")
  # the set given twice, two values: it stops
  rep <- kmc_report("    population: ITT")
  rep$data <- list(population = "SAF")
  expect_error(tfl_template_resolve(rep, study = kmc_study), "write it once, on the report's data")
  # a data map says the set only
  rep <- kmc_report()
  rep$data <- list(population = "SAF", source = "code")
  expect_error(tfl_template_resolve(rep, study = kmc_study), "says its analysis set only")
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
  tfl_ai_study_init(d, adam = "adam", study_id = "KMC-1")
  st <- tfl_read_study_spec(d)
  # (the number at risk on, the default, and off: each builds)
  states <- list(character(), c("  content:", "    risktable: false"),
                 c("  content:", "    legend_position: inside", "    conf_band: pointwise", "    median_line: true"),
                 c("  analysis:", "    conf_type: plain"))
  for (extra in states) {
    f <- tempfile(fileext = ".yml")
    writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
                 "  data:", "    by: TRT01P", paste0("    param: ", param), extra), f)
    o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
    unlink(f)
    expect_identical(o$data$population, "FAS")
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
  pos <- c(at("ggsurvfit(x = fit"), at("add_censor_mark("), at("scale_colour_tfl("), at("scale_fill_tfl("),
           at("scale_y_continuous("), at("coord_cartesian("), at("labs("), at("theme_tfl("),
           at("legend.position"), at("add_risktable("))
  expect_false(anyNA(pos))
  expect_identical(pos, sort(pos))
  for (gone in c("add_confidence_interval", "add_quantile", "scale_colour_manual", "scale_linetype_manual",
                 "linetype_aes", "scale_x_continuous", "conf.int")) {
    expect_false(any(grepl(gone, code, fixed = TRUE)), info = gone)
  }
  expect_true(any(grepl("survfit2(Surv(AVAL, CNSR == 0) ~ TRT01P", code, fixed = TRUE)))
  # (conf_type not given: the KM method's default of the ARD methods, log-log
  # in the sample standard)
  expect_true(any(grepl("conf.type = \"log-log\"", code, fixed = TRUE)))
})

test_that("km_1's conf_type not given is the KM method's default of the catalog in use", {
  code <- function(...) tfl_content_code(tfl_template_resolve(kmc_report(...), study = kmc_study))
  has <- function(x, pat) any(grepl(pat, x, fixed = TRUE))
  # given: the given value, whatever the catalog says
  expect_true(has(code("  analysis:", "    conf_type: plain"), "conf.type = \"plain\""))
  expect_false(has(code("  analysis:", "    conf_type: plain"), "log-log"))
  # given as survfit's own default: nothing is written (survfit's log)
  expect_false(has(code("  analysis:", "    conf_type: log"), "conf.type"))
  # a company's catalog says its own
  m <- tfl_ard_methods()
  m$defaults[m$method == "km"] <- "method.args = list(conf.type = \"plain\")"
  withr::local_options(tflspec.ard_methods = m)
  expect_true(has(code(), "conf.type = \"plain\""))
  expect_false(has(code(), "log-log"))
  expect_true(has(code("  analysis:", "    conf_type: log-log"), "conf.type = \"log-log\""))
  # a catalog that says none: survfit's own default, nothing written
  m$defaults[m$method == "km"] <- ""
  withr::local_options(tflspec.ard_methods = m)
  expect_false(has(code(), "conf.type"))
})

test_that("km_1's data and analysis params reach the steps", {
  code <- function(...) tfl_content_code(tfl_template_resolve(kmc_report(...), study = kmc_study))
  w <- code("    where: !r AGEGR1 == \"<65\"")
  expect_true(any(grepl("filter(PARAMCD == \"OS\", AGEGR1 == \"<65\")", w, fixed = TRUE)), info = paste(w, collapse = "\n"))
  expect_false(any(grepl("AGEGR1", code(), fixed = TRUE)))
  expect_true(any(grepl("tte_time(\"years\")", code("    time_unit: years"), fixed = TRUE)))
  # analysis: the time, the censor and the level
  x <- code("  analysis:", "    time: ADY", "    censor: PARAMN", "    conf_level: 0.9")
  expect_true(any(grepl("Surv(ADY, PARAMN == 0)", x, fixed = TRUE)))
  expect_true(any(grepl("conf.int = 0.9", x, fixed = TRUE)))
  # conf_type: given, survfit's conf.type; not given, none
  x <- code("  analysis:", "    conf_type: plain")
  expect_true(any(grepl("conf.type = \"plain\"", x, fixed = TRUE)))
  x <- code("  analysis:", "    conf_type: log-log")
  expect_true(any(grepl("conf.type = \"log-log\"", x, fixed = TRUE)))
})

test_that("km_1's content params make, or drop, their cards", {
  code <- function(...) {
    a <- c(...)
    tfl_content_code(tfl_template_resolve(kmc_report(if (length(a)) "  content:", a), study = kmc_study))
  }
  has <- function(x, pat) {
    grepl(pat, gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(x, collapse = "\n"))), fixed = TRUE)
  }
  expect_true(has(code("    y_type: risk"), "type = \"risk\""))
  expect_true(has(code("    y_type: risk"), "Cumulative Probability"))
  expect_true(has(code("    y_label: Probability of event"), "Probability of event"))
  expect_true(has(code("    x_label: Months since randomisation"), "Months since randomisation"))
  # colours: a manual scale, and no palette; linetypes: a linetype scale and linetype_aes
  x <- code("    colours: {Drug A: '#0072B2', Drug B: '#D55E00'}")
  expect_true(has(x, "scale_colour_manual("))
  expect_true(has(x, "#0072B2"))
  expect_false(has(x, "scale_colour_tfl("))
  x <- code("    linetypes: {Drug A: solid, Drug B: dashed}")
  expect_true(has(x, "scale_linetype_manual("))
  expect_true(has(x, "linetype_aes = TRUE"))
  # the censor marks, the median line, the band
  expect_false(has(code("    censor_mark: false"), "add_censor_mark"))
  expect_true(has(code("    median_line: true"), "add_quantile(y_value = 0.5"))
  expect_true(has(code("    conf_band: pointwise"), "add_confidence_interval("))
  expect_false(has(code("    conf_band: none"), "add_confidence_interval"))
  # the axis, the legend
  expect_true(has(code("    x_breaks: [0, 12, 24]"), "scale_x_continuous(breaks = c(0, 12, 24))"))
  x <- code("    legend_position: inside", "    legend_inside: bottom_left")
  expect_true(has(x, "c(0.02, 0.02)"))
  expect_true(has(x, "c(0, 0)"))
  expect_true(has(code("    legend_position: none"), "legend.position = \"none\""))
  expect_true(has(code("    legend_title: Arm"), "colour = \"Arm\""))
  expect_true(has(code("    legend_title: Arm"), "legend.title = element_text()"))
  expect_true(has(code(), "legend.title = element_blank()"))
  # the number at risk
  x <- code("    risktable_stats: [n.risk, cum.event]", "    risktable_labels: {n.risk: At risk, cum.event: Events}")
  expect_true(has(x, "cum.event"))
  expect_true(has(x, "At risk"))
  expect_false(has(code("    risktable: false"), "add_risktable"))
  # every card passes the schema, the optional ones on
  o <- tfl_template_resolve(kmc_report("  content:", "    conf_band: pointwise", "    median_line: true",
                                       "    linetypes: {A: solid}", "    colours: {A: red}"),
                            study = kmc_study)
  for (it in o$content) expect_identical(nrow(tfl_schema_check(it)), 0L, info = it$fn)
})

test_that("km_1 reads the series' value for the risk table's headings", {
  expect_identical(tfl_series_read("tflspec_v1")$values$risktable_labels, list(n.risk = "Number at Risk"))
})

test_that("km_1 reads its look values from the series: a study's value changes the program", {
  v <- tfl_series_read("tflspec_v1")$values
  expect_identical(v[c("line_width", "censor_shape", "censor_size", "risk_text_size")],
                   list(line_width = 0.3, censor_shape = 3L, censor_size = 3L, risk_text_size = 3.5))
  root <- tempfile("km1")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- file.path(root, "STUDY-K")
  dir.create(st)
  write_study_yml(st, c("study_id: STUDY-K"))
  copy_series_templates(st, "tflspec_v1/km_1")
  set_series_values(st, "tflspec_v1", list(line_width = 0.5, censor_shape = 4L, censor_size = 2L,
                                           risk_text_size = 4))
  flat <- function(x) gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(x, collapse = "\n")))
  code <- flat(tfl_content_code(tfl_template_resolve(kmc_report(), study = st), study = st))
  expect_true(grepl("linewidth = 0.5", code, fixed = TRUE))
  expect_true(grepl("add_censor_mark(shape = 4, size = 2, stroke = 0.6)", code, fixed = TRUE))
  expect_true(grepl("size = 4", code, fixed = TRUE))
  # (the package's values: the program as the defaults write it)
  code0 <- flat(tfl_content_code(tfl_template_resolve(kmc_report(), study = kmc_study)))
  expect_true(grepl("linewidth = 0.3", code0, fixed = TRUE))
  expect_true(grepl("size = 3.5", code0, fixed = TRUE))
})
