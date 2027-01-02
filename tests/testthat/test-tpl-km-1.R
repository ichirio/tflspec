# The series template f_km: a KM figure whose content is ggsurvfit's
# cards (the code SPEC form), its data two data rows (spec 2-7, #1156).
# Fictional data only.

kmc_study <- list(settings = list())

kmc_report <- function(...) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/f_km",
               "  population: FAS", "  by: TRT01P", "  param: OS", ...), f)
  .series_read_yaml(f)
}

kmc_fns <- function(o) vapply(o$content, function(it) .schema_fn_name(it$fn), "")

# the code of f_km's model item
kmc_model <- function(o) {
  a <- o$ard$analyses
  as.character(a[[match("km_fit", vapply(a, `[[`, "", "id"))]]$code)
}

kmc_rows <- function(o) stats::setNames(o$data, vapply(o$data, `[[`, "", "id"))

test_that("f_km resolves: its data two rows filled in, its content the cards", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_s3_class(o, "tfl_output")
  expect_identical(o$kind, "figure")
  expect_null(o$figure)
  # (its one analysis the curves' model, an object of the report: no ARD)
  expect_identical(vapply(o$ard$analyses, `[[`, "", "id"), "km_fit")
  expect_identical(o$ard$analyses[[1L]]$type, "model")
  r <- kmc_rows(o)
  expect_identical(names(r), c("adsl_sub", "adtte_sub"))
  # (the analysis set on the subjects' row, the series' efficacy set)
  expect_identical(r$adsl_sub$population, "FAS")
  expect_null(r$adsl_sub$where)
  expect_identical(r$adtte_sub$subjects_in, "adsl_sub")
  expect_identical(r$adtte_sub$add, "TRT01P")
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\"")
  expect_identical(as.character(r$adtte_sub$then), "tte_time(\"months\")")
  expect_identical(kmc_fns(o), c("ggsurvfit", "add_censor_mark", "scale_colour_tfl", "scale_fill_tfl", "scale_x_continuous",
                                 "scale_y_continuous", "coord_cartesian", "labs", "theme_tfl", "theme", "theme",
                                 "add_risktable", "rtfplot"))
  # each card passes the schema (the fit and the figure style's values as R)
  for (it in o$content) expect_identical(nrow(tfl_schema_check(it)), 0L, info = it$fn)
  # no R in derive: the template's derive: holds no !r (spec 6-8-6)
  d <- .series_read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "f_km.yml"))$derive
  expect_false(any(rapply(d, function(x) inherits(x, "tfl_r"), how = "unlist")))
  # the parameter: required, no default (canon 12-11), a report's own value;
  # none (!unset) is no KM: it stops
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/f_km",
               "  population: FAS", "  by: TRT01P"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study), "needs param", fixed = TRUE)
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/f_km",
               "  population: FAS", "  by: TRT01P", "  param: PFS"), f)
  o <- tfl_template_resolve(.series_read_yaml(f), study = kmc_study)
  expect_identical(as.character(kmc_rows(o)$adtte_sub$where), "PARAMCD == \"PFS\"")
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/f_km",
               "  population: FAS", "  by: TRT01P", "  param: !unset"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study), "param", fixed = TRUE)
})

test_that("f_km's filters: where on adtte_sub after the parameter, subject_where on adsl_sub (canon 12-07)", {
  r <- kmc_rows(tfl_template_resolve(kmc_report("  where: !r AGEGR1 == \"<65\"",
                                                "  subject_where: !r SEX == \"F\""), study = kmc_study))
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\" & AGEGR1 == \"<65\"")
  expect_s3_class(r$adtte_sub$where, "tfl_r")
  # (the where list's conditions: one whose top is `|` in parentheses, #1383 C)
  r2 <- kmc_rows(tfl_template_resolve(kmc_report("  where: !r AGEGR1 == \"<65\" | SEX == \"F\""),
                                      study = kmc_study))
  expect_identical(as.character(r2$adtte_sub$where), "PARAMCD == \"OS\" & (AGEGR1 == \"<65\" | SEX == \"F\")")
  expect_identical(as.character(r$adsl_sub$where), "SEX == \"F\"")
  # a report's data row of the same id adds to the template's
  rep <- kmc_report()
  rep$data <- list(list(id = "adtte_sub", arrange = list("USUBJID")))
  r <- kmc_rows(tfl_template_resolve(rep, study = kmc_study))
  expect_identical(as.character(r$adtte_sub$where), "PARAMCD == \"OS\"")
  expect_identical(unlist(r$adtte_sub$arrange), "USUBJID")
  # its where: is added to the template's, both hold (SR1379)
  rep$data <- list(list(id = "adtte_sub", where = tfl_r("AVAL > 0")))
  r <- kmc_rows(tfl_template_resolve(rep, study = kmc_study))
  expect_identical(gsub("# condition of [^\n]*\n|\n", " ", as.character(r$adtte_sub$where)) |> trimws() |> gsub(pattern = "\\s+", replacement = " "),
                   "PARAMCD == \"OS\" & AVAL > 0")
})

test_that("f_km' program is the card chain, ggsurvfit() + ... + add_risktable()", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  code <- tfl_content_code(o)
  flat <- function(x) gsub("\\s+\\)", ")", gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(x, collapse = "\n"))))
  expect_true(grepl(paste0("content <- ggsurvfit(x = km_fit, ",
                           "type = \"survival\", linewidth = tfl_num(\"line_width\", \"km\")) +"),
                    flat(code), fixed = TRUE))
  expect_identical(kmc_model(o), paste0("survfit2(Surv(AVAL, CNSR == 0) ~ TRT01P, data = data, ",
                                        "conf.type = \"log-log\", conf.int = 0.95)"))
  expect_false(any(grepl("FASFL", code, fixed = TRUE)))
  expect_true(grepl(paste0("add_censor_mark(shape = tfl_setting(\"censor_shape\", \"km\"), ",
                           "size = tfl_num(\"censor_size\", \"km\"), stroke = tfl_num(\"censor_stroke\", \"km\"), ",
                           "show.legend = FALSE) +"),
                    flat(code), fixed = TRUE))
  expect_true(grepl(paste0("add_risktable(risktable_stats = \"{ifelse(n.risk == 0 & n.event == 0 & ",
                           "n.censor == 0, '', n.risk)}\", stats_label = \"Number of Patients at Risk\""),
                    flat(code), fixed = TRUE))
  expect_true(grepl("Number of Patients at Risk", flat(code), fixed = TRUE))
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
  expect_true(any(grepl("breaks = c(0, 6, 12),", code2, fixed = TRUE)))
  expect_true(any(grepl("limits = function(x, b = c(0, 6, 12))", code2, fixed = TRUE)))
  expect_true(any(grepl("legend.position = \"inside\"", code2, fixed = TRUE)))
  expect_true(any(grepl("legend.background = element_rect(", code2, fixed = TRUE)))
  o3 <- tfl_template_resolve(kmc_report("  time_unit: days", "  x_breaks: [0, 100, 200]"),
                             study = kmc_study)
  code3 <- tfl_content_code(o3)
  expect_true(grepl("times = c(0, 100, 200)", flat(code3), fixed = TRUE))
  expect_false(any(grepl("30.4375", code3, fixed = TRUE)))
  expect_true(any(grepl("Time (Days)", code3, fixed = TRUE)))
})

test_that("f_km' x label follows each of the four time units", {
  for (u in c("days", "weeks", "months", "years")) {
    o <- tfl_template_resolve(kmc_report(paste0("  time_unit: ", u)), study = kmc_study)
    code <- tfl_content_code(o)
    expect_true(any(grepl(paste0("Time (", tools::toTitleCase(u), ")"), code, fixed = TRUE)), info = u)
  }
})

test_that("f_km' set: the argument population -- required, a series name or a value, the report's row (A2)", {
  # required: no default (canon 12-11); the series' efficacy set by its name
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_identical(kmc_rows(o)$adsl_sub$population, "FAS")
  expect_identical(attr(o, "args")$population, "FAS")
  expect_identical(attr(o, "origins")[["population"]], "report")
  # a value given as the template's argument
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/f_km",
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

test_that("f_km' figure builds on the package's sample data", {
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
    writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/f_km",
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

# ---- f_km's parameters: each one's effect on the program
test_that("f_km with the defaults writes the cards in this order", {
  code <- tfl_content_code(tfl_template_resolve(kmc_report(), study = kmc_study))
  at <- function(pat) grep(pat, code, fixed = TRUE)[1L]
  pos <- c(at("ggsurvfit("), at("add_censor_mark("), at("scale_colour_tfl("), at("scale_fill_tfl("),
           at("scale_x_continuous("), at("scale_y_continuous("), at("coord_cartesian("), at("labs("), at("theme_tfl("),
           at("legend.position"), at("add_risktable("))
  expect_false(anyNA(pos))
  expect_identical(pos, sort(pos))
  for (gone in c("add_confidence_interval", "add_quantile", "scale_colour_manual", "scale_linetype_manual",
                 "linetype_aes", "legend.background", "legend.title")) {
    expect_false(any(grepl(gone, code, fixed = TRUE)), info = gone)
  }
  # (conf_type not given: the series' conf_type, log-log)
  expect_match(kmc_model(tfl_template_resolve(kmc_report(), study = kmc_study)),
               "conf.type = \"log-log\"", fixed = TRUE)
})

test_that("f_km's analysis params reach the fit; the data params its rows", {
  code <- function(...) kmc_model(tfl_template_resolve(kmc_report(...), study = kmc_study))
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
  copy_series_templates(st, "tflspec_v1/f_km")
  set_series_values(st, "tflspec_v1", list(conf_type = "plain"))
  expect_true(has(kmc_model(tfl_template_resolve(kmc_report(), study = st)), "conf.type = \"plain\""))
})

test_that("f_km's content params make, or drop, their cards", {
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
  expect_true(has(code("  x_breaks: [0, 12, 24]"), "breaks = c(0, 12, 24),"))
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

# a resolved f_km's program as one line
kmc_flat <- function(...) {
  o <- tfl_template_resolve(kmc_report(...), study = kmc_study)
  gsub("\\s+\\)", ")", gsub("\\(\\s+", "(", gsub("\\s+", " ", paste(tfl_content_code(o), collapse = "\n"))))
}

test_that("SR1215 f_km's x_max ends the time axis at what is shown; none: ggplot2's", {
  expect_match(kmc_flat("  x_max: 24"), "coord_cartesian(xlim = c(0, 24), ylim = c(0, 1))", fixed = TRUE)
  expect_match(kmc_flat(), "coord_cartesian(ylim = c(0, 1))", fixed = TRUE)
})

test_that("SR1259 f_km's shapes, ref_x and ref_y change the drawing only; x_min is not passed by default", {
  more <- c("  shapes: {Placebo: circle, Drug: triangle}", "  ref_x: [12, 24]", "  ref_y: 0.25")
  plain <- tfl_template_resolve(kmc_report(), study = kmc_study)
  o <- tfl_template_resolve(kmc_report(more), study = kmc_study)
  # (what is computed is the same: the data rows and the model)
  expect_identical(o$data, plain$data)
  expect_identical(o$ard$analyses, plain$ard$analyses)
  x <- kmc_flat(more)
  expect_match(x, "geom_vline(xintercept = c(12, 24)", fixed = TRUE)
  expect_match(x, "geom_hline(yintercept = 0.25", fixed = TRUE)
  expect_match(x, "scale_shape_manual(", fixed = TRUE)
  p <- kmc_flat()
  expect_false(grepl("geom_vline|geom_hline|scale_shape_manual|xlim", p))
  # (x_min given: the axis starts there)
  expect_match(kmc_flat("  x_min: 6", "  x_max: 24"), "xlim = c(6, 24)", fixed = TRUE)
})

test_that("SR0154 a figure of cards with plot: stops as an old form, and says what to write", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: KMC-2"))
  copy_series_templates(d, series = "tflspec_v1")
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/f_km", "  population: FAS",
               "  by: TRT01P", "  param: OS", "plot: {x_min: 0, x_max: 24}"), f)
  expect_error(tfl_read_output(f), "`plot`: a figure report's `plot:`, `plots:` and `compose:`", fixed = TRUE)
})

test_that("SR1216 SR0817 f_km's median line and y breaks are the figure style's, the band's alpha its own", {
  x <- kmc_flat("  median_line: true", "  conf_band: pointwise")
  expect_match(x, paste0("add_quantile(y_value = 0.5, linetype = tfl_setting(\"median_linetype\", \"km\"), ",
                         "colour = tfl_setting(\"median_colour\", \"km\"), ",
                         "linewidth = tfl_num(\"median_line_width\", \"km\"))"), fixed = TRUE)
  expect_match(x, "scale_y_continuous(breaks = seq(0, 1, by = tfl_num(\"y_by\", \"km\")))", fixed = TRUE)
  expect_match(x, "alpha = 0.2", fixed = TRUE)
  env <- new.env()
  eval(parse(text = tfl_fig_setup_code()), env)
  expect_identical(env$tfl_setting("median_linetype", "km"), "dashed")
  expect_identical(env$tfl_setting("median_colour", "km"), "grey50")
  expect_identical(env$tfl_num("median_line_width", "km"), 0.3)
  expect_identical(env$tfl_num("y_by", "km"), 0.2)
})

test_that("SR0559 a study's figure style reaches a figure of cards: its program sets it before them", {
  root <- withr::local_tempdir()
  st <- file.path(root, "STUDY-K")
  dir.create(st)
  write_study_yml(st, c("study_id: STUDY-K"))
  copy_series_templates(st, "tflspec_v1/f_km")
  f <- list.files(st, pattern = "^style_figure[.]yml$", recursive = TRUE, full.names = TRUE)
  y <- readLines(f, encoding = "UTF-8")
  writeLines(sub("key: \"median_linetype\", value: \"dashed\"", "key: \"median_linetype\", value: \"dotted\"", y,
                 fixed = TRUE), f, useBytes = TRUE)
  code <- tfl_content_code(tfl_template_resolve(kmc_report("  median_line: true"), study = st), study = st)
  env <- new.env()
  eval(parse(text = tfl_fig_setup_code()), env)
  ex <- parse(text = code, keep.source = FALSE)
  # (one line a setting the study's style changes, SR0726: here the one)
  set <- Filter(function(e) is.call(e) && startsWith(deparse(e)[1L], "tfl_settings"), as.list(ex))
  expect_length(set, 1L)
  eval(set[[1L]], env)
  expect_identical(env$tfl_setting("median_linetype", "km"), "dotted")
  expect_identical(env$tfl_num("line_width", "km"), 0.3)
  # (a style that is tflspec's own: nothing to set)
  expect_false(any(grepl("tfl_settings <-", tfl_content_code(tfl_template_resolve(kmc_report(), study = kmc_study)),
                         fixed = TRUE)))
})

test_that("SR1217 SR1218 f_km's y axis: its range, its breaks, its breaks in %", {
  x <- kmc_flat("  y_min: 0.2", "  y_max: 0.9", "  y_breaks: [0.2, 0.5, 0.9]", "  y_percent: true")
  expect_match(x, "coord_cartesian(ylim = c(0.2, 0.9))", fixed = TRUE)
  expect_match(x, "scale_y_continuous(breaks = c(0.2, 0.5, 0.9), labels = scales::label_percent())", fixed = TRUE)
})

test_that("SR1219 f_km's axis titles wrap at axis_title_width; !unset: no wrap", {
  long <- "  x_label: Time since the first dose of the study treatment in months"
  expect_match(kmc_flat(long, "  axis_title_width: 20"),
               "Time since the first\\ndose of the study\\ntreatment in months", fixed = TRUE)
  expect_match(kmc_flat(long), "Time since the first dose of the study treatment\\nin months", fixed = TRUE)
  expect_match(kmc_flat(long, "  axis_title_width: !unset"),
               "Time since the first dose of the study treatment in months", fixed = TRUE)
})

test_that("SR1225 f_km's number at risk: a group's first 0 shown, blank after it; the headings kept", {
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  d <- data.frame(ARM = rep(c("A", "B"), each = 4L), AVAL = c(3, 6, 9, 12, 1, 2, 3, 4), CNSR = 0)
  fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = d)
  # the texts of the figure with the card's risk table at 0, 5, 10, 15, a grob each
  drawn <- function(stats) {
    o <- tfl_template_resolve(kmc_report(paste0("  risktable_stats: [", stats, "]")), study = kmc_study)
    a <- o$content[[match("add_risktable", kmc_fns(o))]]$args
    p <- ggsurvfit::ggsurvfit(fit) +
      ggsurvfit::add_risktable(risktable_stats = unlist(a$risktable_stats), stats_label = unlist(a$stats_label),
                               times = c(0, 5, 10, 15))
    text <- list()
    walk <- function(x) {
      if (inherits(x, "text")) text[[length(text) + 1L]] <<- as.character(x$label)
      for (k in if (inherits(x, "gtable")) x$grobs else x$children) walk(k)
    }
    walk(patchwork::patchworkGrob(ggsurvfit::ggsurvfit_build(p)))
    text
  }
  text <- drawn("n.risk")
  n <- text[lengths(text) == 8L][[1L]]
  # (A's last subject leaves at 12, B's at 4)
  expect_setequal(list(n[1:4], n[5:8]), list(c("4", "3", "1", "0"), c("4", "0", "", "")))
  expect_true("Number of Patients at Risk" %in% unlist(text))
  expect_true(all(c("Number of Patients at Risk", "Events") %in% unlist(drawn("n.risk, cum.event"))))
})

test_that("SR1258 f_km reads the series' value for the risk table's headings", {
  expect_identical(tfl_series_read("tflspec_v1")$values$risktable_labels, list(n.risk = "Number of Patients at Risk"))
})

test_that("f_km's look is the figure style's km rows, read by the program (canon 12-07)", {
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

# ---- f_km's summary table (SR0162, SR0937-SR0941)
# (its ARD's rows: without the curves' model)
kms_analyses <- function(o) setdiff(vapply(o$ard$analyses %||% list(), function(a) a$id, ""), "km_fit")

test_that("SR0937 f_km's summary is off by default: no card, no analysis rows", {
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_false("tfl_km_summary" %in% kmc_fns(o))
  expect_length(kms_analyses(o), 0L)
  expect_identical(as.character(kmc_rows(o)$adtte_sub$then), "tte_time(\"months\")")
  # (below the figure, not in the legend's corner)
  expect_identical(attr(o, "args")$summary_position, "below")
  expect_false(identical(attr(o, "args")$summary_position, attr(o, "args")$legend_inside))
  expect_identical(tfl_series_read("tflspec_v1")$values$summary_labels$median, "Median")
})

test_that("SR0938 SR0162 summary_stats places the card and its rows: COX for hr, LOGRANK for pvalue", {
  o <- tfl_template_resolve(kmc_report("  summary_stats: [n, events, median_ci]"), study = kmc_study)
  expect_identical(kms_analyses(o), c("KM", "EVENTS"))
  expect_true("tfl_km_summary" %in% kmc_fns(o))
  # the card comes after the number at risk (its part is stacked under it); every card passes the schema
  expect_gt(match("tfl_km_summary", kmc_fns(o)), match("add_risktable", kmc_fns(o)))
  for (it in o$content) expect_identical(nrow(tfl_schema_check(it)), 0L, info = it$fn)
  # (no comparison: the records' steps are the time only)
  expect_identical(as.character(kmc_rows(o)$adtte_sub$then), "tte_time(\"months\")")
  o <- tfl_template_resolve(kmc_report("  summary_stats: [n, hr_ci]", "  ref_group: Drug A"), study = kmc_study)
  expect_identical(kms_analyses(o), c("KM", "EVENTS", "COX"))
  expect_true(grepl("tfl_check_groups(\"TRT01P\"", as.character(kmc_rows(o)$adtte_sub$then), fixed = TRUE))
  o <- tfl_template_resolve(kmc_report("  summary_stats: [hr]", "  ref_group: Drug A"), study = kmc_study)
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
  expect_identical(as.character(r[[4L]]), c("HR (95% CI), B vs A", "0.46 (0.12, 1.50)"))
  expect_identical(as.character(r[[5L]]), c("p-value", "<0.0001"))
  expect_identical(tflspec:::.kms_p(0.12345), "0.1235")
  l <- tfl_km_summary(ard, stats = c("n", "pvalue"), labels = list(n = "Subjects"), position = "bottom_left")
  expect_s3_class(l, "LayerInstance")
  expect_error(tfl_km_summary(ard, stats = "censored"), "takes n, events")
  expect_error(tfl_km_summary(ard[ard$group1_level %in% "A" | ard$analysis_id == "LOGRANK", ],
                              stats = c("n", "pvalue")),
               "pvalue compare the groups.*take pvalue out of summary_stats")
})

test_that("SR0162 tfl_km_summary(): drawn, the table keeps its corner (not the whole panel over the curves)", {
  ard <- tibble::tibble(analysis_id = "EVENTS", group1 = "ARM", group1_level = list("A", "A"),
                        variable = "CNSR", variable_level = list(0, 0), stat_name = c("n", "N"),
                        stat = list(5, 10), error = list(NULL, NULL))
  p <- ggplot2::ggplot(data.frame(x = 0:1, y = 1:0), ggplot2::aes(x, y)) + ggplot2::geom_step() +
    tfl_km_summary(ard, stats = "n", position = "bottom_left")
  g <- ggplot2::ggplotGrob(p)
  panel <- g$grobs[[which(g$layout$name == "panel")]]
  ann <- grid::getGrob(panel, "tfl_km_summary", grep = TRUE, global = TRUE)
  ann <- if (inherits(ann, "grob")) ann else ann[[1L]]
  tbl <- grid::getGrob(ann, "tfl_km_summary_table")
  expect_false(is.null(tbl))
  expect_identical(tbl$vp$valid.just, c(0, 0))
})

test_that("SR0162 tfl_km_summary(): the comparisons' long headings do not widen the groups' columns", {
  one <- list(c("", "N"), c("A", "10"))
  long <- structure(c("HR (95% CI), a long arm name vs another", "0.69 (0.45, 1.05)"), compare = TRUE)
  inches <- function(rows) {
    w <- tflspec:::.kms_grob(rows, "bottom_left", 3)$children[[1L]]$vp$width
    grid::convertWidth(w, "inches", valueOnly = TRUE)
  }
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  wide <- list(c("", "a heading as wide as the comparisons are"), c("A", "10"))
  expect_gt(inches(c(one, list(long))), inches(one))
  # under wide columns the comparisons take no more room
  expect_equal(inches(c(wide, list(long))), max(inches(wide), inches(list(long))))
})

test_that("SR0940 tfl_check_groups(): the data as they are, or a stop that says why", {
  d <- data.frame(ARM = c("A", "B", NA))
  expect_identical(tfl_check_groups(d, "ARM"), d)
  expect_error(tfl_check_groups(d[c(1, 3), , drop = FALSE], "ARM", why = "Take hr out."),
               "the data have 1 group of ARM \\(A\\); 2 or more are needed. Take hr out.")
  expect_error(tfl_check_groups(d, "NOPE"), "`by` is the name of a column")
})

# a study of the package's sample data (SAMPLE-01's ADSL and ADTTE) with the
# package's own tflspec_v1, and one report F-9 of f_km with `extra` lines:
# its resolved report, its ARD and the figure
kms_build <- function(extra, env = parent.frame(), adam = tfl_example_adam()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  for (x in c("ADSL", "ADTTE")) {
    haven::write_xpt(.ai_chr(adam[[x]]), file.path(d, "adam", paste0(tolower(x), ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SAMPLE-01")
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE, recursive = TRUE)
  writeLines(c("id: F-9", "kind: figure", "label: KM", "template:", "  name: tflspec_v1/f_km",
               "  population: FAS", "  param: OS", extra), file.path(d, "spec", "outputs", "F-9.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, d, output_id = "F-9", save = FALSE))
  list(dir = d, study = st, ard = ard, adam = adam)
}

test_that("SR0162 SR0937 SR0939 f_km's summary on SAMPLE-01: 2 groups, the numbers the ARD's", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  b <- kms_build(c("  by: TRT01P", "  summary_stats: [n, events, median_ci, hr_ci, pvalue]", "  ref_group: Drug A"))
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
  # (the curves' model is the figure's own: the ARD program, which reads none, does not make it, SR1203)
  expect_false(any(grepl("km_fit", tfl_ard_code(b$study, "F-9"), fixed = TRUE)))
  # the figure builds with the table
  data <- c(data, list(ard = b$ard))
  # (the report as read, its template not applied: an error that says what to call, SR1249)
  expect_error(tfl_content_run(o, data, study = b$study), "not applied yet.*tfl_resolve_output")
  ro <- tfl_resolve_output(o, b$study)
  p <- suppressWarnings(suppressMessages(tfl_content_run(ro, data, study = b$study)))
  expect_true(inherits(p, "ggplot"))
  expect_gt(length(p$layers), 0L)
  expect_no_error(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))))
})

test_that("SR0940 f_km's summary on SAMPLE-01, 1 group: per group only builds; a comparison stops", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx")) skip_if_not_installed(p)
  b <- kms_build(c("  by: STUDYID", "  summary_stats: [n, events, median_ci]"))
  expect_setequal(unique(b$ard$analysis_id), c("KM", "EVENTS"))
  r <- tflspec:::.kms_rows(b$ard, c("n", "events", "median_ci"),
                           list(km = "KM", events = "EVENTS"), tflspec:::.kms_labels)
  expect_length(r, 2L)
  for (s in c("hr_ci", "pvalue")) {
    expect_error(suppressMessages(kms_build(c("  by: STUDYID", paste0("  summary_stats: [n, ", s, "]"), "  ref_group: X"))),
                 "1 group of STUDYID.*take them out of summary_stats", info = s)
  }
})

# ---- the review's fixes: the setup, the ARD, the reference level, conf_level

# the ARD of the four analyses f_km makes, from a data frame of ARM, AVAL and
# CNSR (0 the event), as cardx makes them
kms_synth <- function(d, level = 0.95, type = "log-log") {
  f <- survival::Surv(AVAL, CNSR == 0) ~ ARM
  one <- function(x, id) {
    x <- as.data.frame(x)
    x$analysis_id <- id
    x
  }
  dd <- droplevels(d)
  dplyr::bind_rows(
    one(cardx::ard_survival_survfit(
      eval(bquote(survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = dd,
                                    conf.type = .(type), conf.int = .(level)))), probs = 0.5), "KM"),
    one(cards::ard_tabulate_value(d, by = ARM, variables = CNSR, value = list(CNSR = 0)), "EVENTS"),
    one(cardx::ard_regression(survival::coxph(f, data = dd), exponentiate = TRUE, conf.level = level),
        "COX"),
    one(cardx::ard_survival_survdiff(f, data = dd), "LOGRANK"))
}

kms_ids <- list(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK")

test_that("SR1220 SR1221 SR1222 SR1223 f_km's summary: its reference group, strata and decimals; the legend's N", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  b <- kms_build(c("  by: TRT01P", "  summary_stats: [median, hr_ci, pvalue]", "  ref_group: Drug B",
                   "  strata: [SEX]", "  formats: {median: 2, pvalue: 3}", "  legend_n: true"))
  adtte <- merge(b$adam$ADTTE[b$adam$ADTTE$PARAMCD == "OS", setdiff(names(b$adam$ADTTE), c("TRT01P", "SEX"))],
                 b$adam$ADSL[b$adam$ADSL$FASFL == "Y", c("USUBJID", "TRT01P", "SEX")], by = "USUBJID")
  adtte$AVAL <- adtte$AVAL / 30.4375
  adtte$ARM <- relevel(factor(adtte$TRT01P), ref = "Drug B")
  # the hazard ratio of a stratified Cox model against ref_group, the p-value of a stratified log-rank test
  cx <- summary(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ ARM + survival::strata(SEX), data = adtte))$conf.int
  p <- survival::survdiff(survival::Surv(AVAL, CNSR == 0) ~ ARM + survival::strata(SEX), data = adtte)$pvalue
  r <- tflspec:::.kms_rows(b$ard, c("median", "hr_ci", "pvalue"), kms_ids, tflspec:::.kms_labels,
                           tflspec:::.kms_digits_for(list(median = 2, pvalue = 3)))
  expect_identical(vapply(r, `[[`, "", 1L)[-1L], c("Drug A", "Drug B", "HR (95% CI), Drug A vs Drug B", "p-value"))
  expect_match(r[[2L]][2L], "^[0-9]+[.][0-9]{2}$")
  expect_identical(r[[4L]][2L], tflspec:::.kms_ci(cx[1L, 1L], cx[1L, 3L], cx[1L, 4L], 2))
  expect_identical(r[[5L]][2L], tflspec:::.kms_p(p, 3))
  expect_identical(tflspec:::.kms_p(0.0004, 3), "<0.001")
  # the figure: the legend's names with the analysis set's N, the groups' order kept; the curves not stratified
  ro <- tfl_resolve_output(tfl_read_outputs(b$dir)[["F-9"]], b$study)
  data <- c(stats::setNames(b$adam, tolower(names(b$adam))), list(ard = b$ard))
  fig <- suppressWarnings(suppressMessages(tfl_content_run(ro, data, study = b$study)))
  n <- table(b$adam$ADSL$TRT01P[b$adam$ADSL$FASFL == "Y"])
  # (the legend's names, read from the drawn figure: the table below makes it a patchwork)
  expect_true(all(sprintf("%s (N=%d)", names(n), as.integer(n)) %in% kc_drawn_colours(fig)$texts))
  expect_match(kmc_model(ro), "~ TRT01P,", fixed = TRUE)
  # nothing given: the first group with subjects, no strata, no N
  flat <- kmc_flat("  summary_stats: [hr, pvalue]", "  ref_group: Drug A")
  expect_false(grepl("tfl_legend_n", flat, fixed = TRUE))
  code <- paste(unlist(lapply(tfl_template_resolve(kmc_report("  summary_stats: [hr, pvalue]", "  ref_group: Drug A"),
                                                   study = kmc_study)$ard$analyses, function(a) as.character(a$args))),
                collapse = "\n")
  expect_false(grepl("strata(", code, fixed = TRUE))
})

kms_three <- function() {
  set.seed(11)
  d <- data.frame(ARM = rep(c("P", "L", "H"), c(24, 20, 16)), AVAL = rexp(60, 0.1) + 1,
                  CNSR = rbinom(60, 1, 0.3))
  d$ARM <- factor(d$ARM, levels = c("P", "L", "H"))
  d
}

test_that("SR0939 SR0162 3 groups: an HR row a group against the first, one log-rank p; the numbers coxph's and survdiff's", {
  for (p in c("survival", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  d <- kms_three()
  ard <- kms_synth(d)
  r <- tflspec:::.kms_rows(ard, c("n", "events", "median_ci", "hr_ci", "pvalue"), kms_ids, tflspec:::.kms_labels)
  expect_identical(vapply(r, `[[`, "", 1L),
                   c("", "P", "L", "H", "HR (95% CI), L vs P", "HR (95% CI), H vs P", "p-value"))
  cx <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = d)
  hr <- exp(cbind(stats::coef(cx), stats::confint(cx)))
  expect_identical(r[[5L]][2L], tflspec:::.kms_ci(hr[1, 1], hr[1, 2], hr[1, 3], 2))
  expect_identical(r[[6L]][2L], tflspec:::.kms_ci(hr[2, 1], hr[2, 2], hr[2, 3], 2))
  sd <- survival::survdiff(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = d)
  expect_identical(r[[7L]][2L], tflspec:::.kms_p(stats::pchisq(sd$chisq, 2, lower.tail = FALSE)))
})

test_that("SR0162 the N and events of each group are the data's", {
  for (p in c("survival", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  d <- kms_three()
  r <- tflspec:::.kms_rows(kms_synth(d), c("n", "events"), kms_ids, tflspec:::.kms_labels)
  for (g in c("P", "L", "H")) {
    row <- r[[match(g, vapply(r, `[[`, "", 1L))]]
    expect_identical(row[2:3], c(as.character(sum(d$ARM == g)), as.character(sum(d$ARM == g & d$CNSR == 0))))
  }
})

test_that("SR0941 a median not reached is NE, and a group with no event shows 0 events", {
  for (p in c("survival", "cards", "cardx")) skip_if_not_installed(p)
  d <- kms_three()
  d$CNSR[d$ARM == "H"] <- 1
  r <- suppressWarnings(tflspec:::.kms_rows(kms_synth(d), c("n", "events", "median_ci"), kms_ids,
                                            tflspec:::.kms_labels))
  expect_identical(r[[4L]], c("H", "16", "0", "NE (NE, NE)"))
  expect_false(grepl("NE", r[[2L]][4L], fixed = TRUE))
})

test_that("SR0939 a level of the ARD with no subjects is not the reference, and has no HR row", {
  for (p in c("survival", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  d <- kms_three()
  # the code list's first level (P) has no records: High is against Low
  d1 <- d[d$ARM != "P", ]
  r <- tflspec:::.kms_rows(kms_synth(d1), c("n", "hr", "pvalue"), kms_ids, tflspec:::.kms_labels)
  nm <- vapply(r, `[[`, "", 1L)
  # (the group with no subjects is no row: it is not in the curves either)
  expect_identical(nm, c("", "L", "H", "HR, H vs L", "p-value"))
  cx <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = droplevels(d1))
  expect_identical(r[[4L]][2L], tflspec:::.kms_fmt(exp(stats::coef(cx))[[1L]], 2))
  # an empty level that is not the first: no row for it, no NE
  d2 <- d[d$ARM != "L", ]
  r <- tflspec:::.kms_rows(kms_synth(d2), c("n", "hr"), kms_ids, tflspec:::.kms_labels)
  expect_identical(vapply(r, `[[`, "", 1L)[-1L], c("P", "H", "HR, H vs P"))
  expect_false(any(unlist(r) %in% "NE"))
  # one group with subjects: the stop of a single group
  ard <- kms_synth(d)
  zero <- ard$analysis_id == "EVENTS" & !tflspec:::.kms_chr(ard$group1_level) %in% "H" & ard$stat_name %in% c("n", "N")
  ard$stat[zero] <- list(0L)
  expect_error(tflspec:::.kms_rows(ard, "hr", kms_ids, tflspec:::.kms_labels),
               "compare the groups, and the data have 1 group")
})

test_that("SR1220 SR1391 f_km: ref_group is required with hr or hr_ci; missing stops before the data, one no group has names the groups", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  # (missing: the resolve's stop, naming the argument and the group variable)
  for (st in c("[n, hr_ci]", "[hr]", "[hr, pvalue]")) {
    e <- tryCatch(tfl_template_resolve(kmc_report(paste0("  summary_stats: ", st)), study = kmc_study),
                  error = function(e) e)
    expect_s3_class(e, "tflspec_template_args_missing")
    expect_match(conditionMessage(e),
                 "tflspec_v1/f_km: needs ref_group for hr and hr_ci: give the control group, one of the values of TRT01P.",
                 fixed = TRUE)
  }
  # (no hr, no hr_ci: nothing is asked, ref_group given or not)
  expect_no_error(tfl_template_resolve(kmc_report("  summary_stats: [n, pvalue]"), study = kmc_study))
  expect_no_error(tfl_template_resolve(kmc_report("  summary_stats: [n, pvalue]", "  ref_group: Drug A"), study = kmc_study))
  expect_no_error(tfl_template_resolve(kmc_report(), study = kmc_study))
  # (a value no group has: the groups of the data, the first line says it all)
  expect_error(kms_build(c("  by: TRT01P", "  summary_stats: [n, hr_ci]", "  ref_group: Placebo")),
               "Give the reference group in `ref_group`: the groups of TRT01P in the data are Drug A, Drug B.",
               fixed = TRUE)
})

test_that("SR0939 the real program, first code-list arm with no subjects: the HR is against ref_group (Drug B), not NE", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  # three arms in the code list (Drug A, B, C); Drug A's subjects are left out by subject_where
  adam <- tfl_example_adam()
  ids <- adam$ADSL$USUBJID[adam$ADSL$TRT01P == "Drug B"]
  third <- ids[seq_along(ids) %% 2 == 0L]
  for (x in c("ADSL", "ADTTE")) {
    d <- adam[[x]]
    k <- d$USUBJID %in% third
    d$TRT01P[k] <- "Drug C"
    d$TRT01PN[k] <- 3
    adam[[x]] <- d
  }
  b <- suppressWarnings(kms_build(c("  by: TRT01P", "  subject_where: TRT01P != 'Drug A'",
                                    "  summary_stats: [n, hr_ci, pvalue]", "  ref_group: Drug B"), adam = adam))
  r <- tflspec:::.kms_rows(b$ard, c("n", "hr_ci", "pvalue"), kms_ids, tflspec:::.kms_labels)
  expect_identical(vapply(r, `[[`, "", 1L)[-1L],
                   c("Drug B", "Drug C", "HR (95% CI), Drug C vs Drug B", "p-value"))
  expect_false(any(unlist(r) %in% "NE (NE, NE)"))
  # the number is coxph's, on the two arms with subjects
  adtte <- merge(adam$ADTTE[adam$ADTTE$PARAMCD == "OS", setdiff(names(adam$ADTTE), "TRT01P")],
                 adam$ADSL[adam$ADSL$FASFL == "Y" & adam$ADSL$TRT01P != "Drug A", c("USUBJID", "TRT01P")],
                 by = "USUBJID")
  adtte$AVAL <- adtte$AVAL / 30.4375
  cx <- summary(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ factor(TRT01P), data = adtte),
                conf.int = 0.95)$conf.int
  expect_identical(r[[4L]][2L], tflspec:::.kms_ci(cx[1L, 1L], cx[1L, 3L], cx[1L, 4L], 2))
})

test_that("SR0939 the real program with a text by (no code list, no factor): the HR rows build", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  b <- suppressWarnings(kms_build(c("  by: SEX", "  summary_stats: [n, hr_ci, pvalue]", "  ref_group: F")))
  r <- tflspec:::.kms_rows(b$ard, c("n", "hr_ci", "pvalue"), kms_ids, tflspec:::.kms_labels)
  nm <- vapply(r, `[[`, "", 1L)
  expect_match(nm[length(nm) - 1L], "^HR \\(95% CI\\), M vs F$")
  expect_false(any(unlist(r) %in% "NE (NE, NE)"))
})

test_that("SR0938 conf_level: the headings follow it, and it reaches the KM and COX rows", {
  expect_identical(tflspec:::.kms_labels_for(0.9)$median_ci, "Median (90% CI)")
  expect_identical(tflspec:::.kms_labels_for(0.975)$hr_ci, "HR (97.5% CI)")
  expect_identical(tflspec:::.kms_labels_for(0.95), tflspec:::.kms_labels)
  o <- tfl_template_resolve(kmc_report("  summary_stats: [median_ci, hr_ci]", "  ref_group: Drug A", "  conf_type: plain",
                                       "  conf_level: 0.9"), study = kmc_study)
  an <- stats::setNames(o$ard$analyses, vapply(o$ard$analyses, function(a) a$id, ""))
  flat <- function(x) gsub("\\s+", " ", paste(as.character(x$args), collapse = " "))
  expect_match(flat(an$KM), "conf.type = \"plain\", conf.int = 0.9", fixed = TRUE)
  expect_match(flat(an$COX), "conf.level = 0.9", fixed = TRUE)
  code <- gsub("\\s+", " ", paste(tfl_content_code(o), collapse = " "))
  expect_true(grepl("conf_level = 0.9", code, fixed = TRUE))
})

test_that("SR0938 SR0941 f_km's rows on SAMPLE-01 with conf_type plain and conf_level 0.9: the fit's and coxph's intervals", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  b <- kms_build(c("  by: TRT01P", "  summary_stats: [median_ci, hr_ci]", "  ref_group: Drug A", "  conf_type: plain",
                   "  conf_level: 0.9"))
  adtte <- merge(b$adam$ADTTE[b$adam$ADTTE$PARAMCD == "OS", setdiff(names(b$adam$ADTTE), "TRT01P")],
                 b$adam$ADSL[b$adam$ADSL$FASFL == "Y", c("USUBJID", "TRT01P")], by = "USUBJID")
  adtte$AVAL <- adtte$AVAL / 30.4375
  f <- survival::Surv(AVAL, CNSR == 0) ~ TRT01P
  q <- stats::quantile(survival::survfit(f, data = adtte, conf.type = "plain", conf.int = 0.9), probs = 0.5)
  r <- tflspec:::.kms_rows(b$ard, c("median_ci", "hr_ci"), kms_ids, tflspec:::.kms_labels_for(0.9))
  expect_identical(r[[1L]], c("", "Median (90% CI)"))
  expect_identical(r[[2L]][2L], tflspec:::.kms_ci(q$quantile[[1L]], q$lower[[1L]], q$upper[[1L]], 1))
  cx <- survival::coxph(f, data = adtte)
  ci <- exp(stats::confint(cx, level = 0.9))
  expect_identical(r[[4L]][2L], tflspec:::.kms_ci(exp(stats::coef(cx))[[1L]], ci[1, 1], ci[1, 2], 2))
})

test_that("SR0162 the setup writes tfl_km_summary() and tfl_check_groups() and what they call: a session without tflspec runs them", {
  skip_if_not_installed("cards")
  e <- new.env(parent = globalenv())
  tflspec:::.fig_setup_eval(e)
  for (f in c("tfl_km_summary", "%||%", ".kms_rows", ".kms_labels_for")) {
    expect_true(exists(f, envir = e, inherits = FALSE), info = f)
  }
  # (written, not the package's: their environment is the setup's)
  expect_identical(environment(e$tfl_km_summary), e)
  ard <- cards::ard_tabulate_value(data.frame(ARM = c("A", "A", "B"), CNSR = c(0, 1, 0)),
                                   by = ARM, variables = CNSR, value = list(CNSR = 0))
  ard$analysis_id <- "EVENTS"
  expect_s3_class(e$tfl_km_summary(ard, stats = c("n", "events")), "LayerInstance")
})

test_that("SR0162 a figure that gives `ard` to tfl_km_summary() reads the ARD: the program's attribute, the reads", {
  o <- tfl_template_resolve(kmc_report("  summary_stats: [n]"), study = kmc_study)
  expect_true(isTRUE(attr(.content_fig_code_out(o), "ard")))
  expect_true(.reads_items_use_ard(o$content))
  o <- tfl_template_resolve(kmc_report(), study = kmc_study)
  expect_false(isTRUE(attr(.content_fig_code_out(o), "ard")))
  expect_false(.reads_items_use_ard(o$content))
})

test_that("SR0162 the program of f_km's F-9 reads the ARD it gives tfl_km_summary(): ard <- read_ard()", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "cardx")) skip_if_not_installed(p)
  b <- kms_build(c("  by: TRT01P", "  summary_stats: [n, median_ci]"))
  o <- tfl_read_outputs(b$dir)[["F-9"]]
  expect_true(.reads_fig_uses_ard(o, b$study))
  r <- list(id = "F-9", type = "figure", program = "F-9.R", file = "output/tfl/F-9.rtf", output = o,
            process = NA_character_, ard_object = "ard",
            ard_source = list(kind = "own", id = "F-9", step = "1"),
            steps = list(data = NA_character_,
                         content = paste(tfl_content_code(tfl_resolve_output(o, b$study)), collapse = "\n")),
            datasets = character())
  code <- tfl_report_program(r, study = b$study, todo = FALSE)
  expect_true(any(grepl("ard <- read_ard(\"F-9\")", code, fixed = TRUE)))
  expect_true(any(grepl("tfl_km_summary(", code, fixed = TRUE)))
})

test_that("SR0823 f_km without by is an error naming the template and the argument", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-9", "kind: figure", "label: Kaplan-Meier",
               "template:", "  name: tflspec_v1/f_km", "  population: FAS",
               "  param: OS"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = kmc_study),
               "tflspec_v1/f_km needs by", fixed = TRUE)
})

test_that("SR0940 tfl_check_groups() is a study helper: the ARD program's data row finds it without tflspec", {
  expect_true("tfl_check_groups" %in% names(tflspec:::.study_helper_defs()))
  expect_true("tfl_check_groups" %in% tflspec:::.ard_helper_names)
  # the helpers as written, run in an environment that has base R only
  e <- new.env(parent = baseenv())
  eval(parse(text = tfl_helpers_code()), e)
  d <- data.frame(ARM = c("A", "B", NA))
  expect_identical(e$tfl_check_groups(d, "ARM"), d)
  expect_error(e$tfl_check_groups(d[c(1, 3), , drop = FALSE], "ARM", why = "Take hr out."),
               "the data have 1 group of ARM \\(A\\); 2 or more are needed. Take hr out.")
})

test_that("SR0937 tfl_km_summary()'s position defaults to the template's: bottom_left", {
  expect_identical(eval(formals(tfl_km_summary)$position)[1L], "bottom_left")
})

test_that("f_km's program draws the curves from a design list too (a figure read from the planner's sheets)", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards")) skip_if_not_installed(p)
  b <- kms_build("  by: TRT01P")
  o <- tfl_read_outputs(b$dir)[["F-9"]]
  r <- list(id = "F-9", type = "figure", program = "F-9.R", file = "F-9.rtf",
            adata = list(ids = c("adsl_sub", "adtte_sub"), reads = character()), ard_source = list(kind = "none"),
            output = o, spec_output = o, design = tflspec:::.sheets_of_study(b$dir)$figures[["F-9"]],
            size = list(width_in = 7, height_in = 4))
  code <- tfl_report_program(r, study = b$study, shared = list(ard = tflspec:::.ard_spec_of_study(b$study)$spec))
  code <- paste(code, collapse = "\n")
  expect_match(code, "adtte_sub <- adtte", fixed = TRUE)
  expect_match(code, "content <- ggsurvfit(", fixed = TRUE)
  expect_match(code, "add_risktable(", fixed = TRUE)
})

# a study of the package's sample data with one f_km report F-9 and its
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
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE, recursive = TRUE)
  writeLines(c("id: F-9", "kind: figure", "label: KM", "template:", "  name: tflspec_v1/f_km",
               "  population: FAS", "  param: OS", "  by: TRT01P", extra),
             file.path(d, "spec", "outputs", "F-9.yml"))
  suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
}

test_that("SR0424 SR0988 f_km's conf_level against its analyses' conf.level (ard_arg:)", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "broom.helpers")) skip_if_not_installed(p)
  # (the declaration: f_km's conf_level is the ARD's conf.level)
  def <- tflspec:::.tpl_def("tflspec_v1/f_km")
  expect_identical(def$params$conf_level$ard_arg, "conf.level")
  # the levels equal: COX takes conf_level, no row
  p <- kmc_check(c("  conf_level: 0.9", "  summary_stats: [median_ci, hr_ci]", "  ref_group: Drug A"))
  expect_false(any(grepl("conf.level", p$item, fixed = TRUE)))
  # the levels differ: the report's COX row at 0.95 (written), a warning
  p <- kmc_check(c("  conf_level: 0.9", "  summary_stats: [median_ci, hr_ci]", "  ref_group: Drug A",
                   "analysis:", "  - id: COX",
                   "    args: !r 'formula = survival::Surv(AVAL, CNSR == 0) ~ TRT01P, method = \"coxph\", package = \"survival\", exponentiate = TRUE, conf.level = 0.95'"))
  w <- p[p$item == "COX$conf.level", , drop = FALSE]
  expect_identical(nrow(w), 1L)
  expect_identical(w$level, "warning")
  expect_identical(w$output_id, "F-9")
  expect_match(w$message, "`conf_level` 0.9, and the analysis COX computes `conf.level` at 0.95", fixed = TRUE)
  # not written: the function's default (ard_regression() passes 0.95 on)
  p <- kmc_check(c("  conf_level: 0.9", "  summary_stats: [hr_ci]", "  ref_group: Drug A",
                   "analysis:", "  - id: COX",
                   "    args: !r 'formula = survival::Surv(AVAL, CNSR == 0) ~ TRT01P, method = \"coxph\", package = \"survival\"'"))
  w <- p[p$item == "COX$conf.level", , drop = FALSE]
  expect_identical(w$level, "warning")
  expect_match(w$message, "ard_regression()'s default", fixed = TRUE)
})

test_that("the KM summary table rounds by the study's rule, as a table cell does", {
  withr::local_options(rtfreporter.rounding = "sas")
  expect_identical(tflspec:::.kms_fmt(17.45, 1), "17.5")
  expect_identical(tflspec:::.kms_fmt(0.125, 2), "0.13")
  expect_identical(tflspec:::.kms_fmt(NA_real_, 1), "NE")
  withr::local_options(rtfreporter.rounding = "r")
  expect_identical(tflspec:::.kms_fmt(0.125, 2), "0.12")
  expect_identical(tflspec:::.kms_fmt(17.5, 0), "18")
})

test_that("the KM summary frame: every row is as high as the others and the height follows the font size", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  rows <- list(c("", "N"), c("Drug A 20 mg", "10"), c("Placebo", "9"))
  h <- function(fs) {
    fr <- tflspec:::.kms_frame(rows, grid::gpar(fontsize = fs))
    hs <- grid::convertHeight(fr$framevp$layout$heights, "points", valueOnly = TRUE)
    c(hs, grid::convertHeight(grid::grobHeight(fr), "points", valueOnly = TRUE))
  }
  a <- h(8)
  expect_equal(a[1:3], rep(10, 3))
  expect_equal(a[4], 30)
  expect_equal(h(12)[1:3], rep(15, 3))
})

test_that("a report's own line goes before the summary table, which makes two plots of the figure", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-9", "kind: figure", "template:", "  name: tflspec_v1/f_km", "  population: FAS",
               "  by: TRT01P", "  param: OS", "  ref_group: Placebo", "  summary_stats: [n, events]",
               "content:", "  - geom_vline: {xintercept: 6}", "    id: geom_vline_1",
               "  - theme: {legend.position: top}"), f)
  o <- tfl_resolve_output(tfl_read_output(f), structure(kmc_study, class = "tfl_study_spec"))
  fns <- kmc_fns(o)
  expect_identical(utils::tail(fns, 4L), c("geom_vline", "theme", "tfl_km_summary", "rtfplot"))
  # (the items of no summary stay as they are)
  x <- list(tfl_item("geom_line"), tfl_item("rtfplot"), tfl_item("geom_point"))
  expect_identical(vapply(.fig_image_last(x), `[[`, "", "fn"), c("geom_line", "geom_point", "rtfplot"))
  expect_identical(.fig_image_last(list()), list())
})
