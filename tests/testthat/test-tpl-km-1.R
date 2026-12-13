# The series template km_1: a KM figure whose content is ggsurvfit's
# cards (the code SPEC form), its data two data rows (spec 2-7, #1156).
# Fictional data only.

kmc_study <- list(settings = list())

kmc_report <- function(...) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/km_1",
               "  population: FAS", "  by: TRT01P", "  param: OS", ...), f)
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
  # the parameter: required, no default (canon 12-11), a report's own value;
  # none (!unset) is no KM: it stops
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  population: FAS", "  by: TRT01P"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study), "needs param", fixed = TRUE)
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  population: FAS", "  by: TRT01P", "  param: PFS"), f)
  o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
  expect_identical(as.character(kmc_rows(o)$adtte_sub$where), "PARAMCD == \"PFS\"")
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  population: FAS", "  by: TRT01P", "  param: !unset"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study), "param", fixed = TRUE)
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

test_that("km_1' set: the argument population -- required, a series name or a value, the report's row (A2)", {
  # required: no default (canon 12-11); the series' efficacy set by its name
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_identical(kmc_rows(o)$adsl_sub$population, "FAS")
  expect_identical(attr(o, "args")$population, "FAS")
  expect_identical(attr(o, "origins")[["population"]], "report")
  # a value given as the template's argument
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/km_1",
               "  by: TRT01P", "  param: OS", "  population: SAF"), f)
  o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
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
                 "  population: FAS", "  by: TRT01P", paste0("  param: ", param), extra), f)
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

test_that("SR0823 km_1 without by is an error naming the template and the argument", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/km_1", "  population: FAS",
               "  param: OS"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study),
               "tflspec_v1/km_1 needs by", fixed = TRUE)
})
