# A series figure template's report program: tfl_content_code() writes the
# call of the figure content function the template's `figure:` names
# (.fig_content_table()).  Fictional data only.

sfc_study <- list(settings = list())

sfc_report <- function(text) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(text, f)
  .series_read_yaml(f)
}

sfc_km <- function() {
  sfc_report(c(
    "id: F-1", "kind: figure", "label: Kaplan-Meier",
    "template:", "  name: tflspec_v1/f_km_fn", "  population: FAS", "  param: OS",
    "  by: TRT01A", "  time_unit: months"))
}

sfc_forest <- function() {
  sfc_report(c(
    "id: F-2", "kind: figure", "label: Forest",
    "template:", "  name: tflspec_v1/f_forest_hr", "  ref_group: Drug X", "  param: OS", "  subgroup_vars: [SEX]",
    "  by: TRT01A", "  compare: [Drug X]",
    "  conditions:", "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}"))
}

sfc_adtte <- function() {
  set.seed(20261117)
  n <- 40L
  data.frame(
    TRT01A = rep(c("Control", "Drug X"), each = n / 2L),
    SEX = rep(c("F", "M"), times = n / 2L),
    AVAL = round(c(stats::rexp(n / 2L, 1 / 200), stats::rexp(n / 2L, 1 / 320)) + 1),
    CNSR = stats::rbinom(n, 1L, 0.3),
    stringsAsFactors = FALSE)
}

test_that("every content function of the table is a series figure template's one card", {
  tb <- .fig_content_table()
  dir <- dirname(.template_file("tflspec_v1/f_km_fn"))
  figs <- character()
  for (f in list.files(dir, pattern = "[.]yml$", full.names = TRUE)) {
    t <- .series_read_yaml(f)
    expect_null(t[["figure"]])
    k <- .fig_content_card(t)
    if (!is.null(k)) figs <- c(figs, k$name)
  }
  expect_setequal(figs, names(tb))
  # the params a table lists are the function's own
  for (k in names(tb)) {
    fn <- getExportedValue("tflspec", k)
    expect_true("params" %in% names(formals(fn)))
  }
})

test_that("SR0802 a km_simple report's program calls km_curves() with its resolved arguments", {
  o <- tfl_template_resolve(sfc_km(), study = sfc_study)
  expect_identical(.fig_content_card(o)$name, "km_curves")
  code <- tfl_content_code(o)
  expect_identical(code, tfl_content_code(o, template = "call"))
  expect_true(any(grepl("^# template tflspec_v1/f_km_fn", code)))
  expect_true(any(code == "km_fit <- ggsurvfit::survfit2("))
  expect_true(any(code == "  survival::Surv(AVAL, CNSR == 0) ~ TRT01A,"))
  expect_true(any(code == "  data = adtte_sub,"))
  expect_true(any(code == "  conf.type = \"log-log\""))
  expect_true(any(code == "content <- km_curves("))
  expect_true(any(code == "  km_fit = km_fit,"))
  expect_true(any(code == "  ard = ard,"))
  expect_true(any(code == "    time_unit = \"months\","))
  expect_true(any(code == "    legend_position = \"bottom\","))
  # one argument a line, parses
  expect_no_error(parse(text = code, keep.source = FALSE))
})

test_that("SR0828 a forest_hr report's program calls forest_hr() on the ARD with its comparison", {
  o <- tfl_template_resolve(sfc_forest(), study = sfc_study)
  expect_identical(.fig_content_card(o)$name, "forest_hr")
  code <- tfl_content_code(o)
  # (the look params with a default, forest_hr()'s, written as every
  # template argument with a value is)
  expect_identical(code[-1L], c("content <- forest_hr(", "  ard = ard,", "  params = list(",
                                "    compare = \"Drug X\",", "    compare_layout = \"colours\",",
                                "    overall_label = \"All subjects\",",
                                "    size_by_n = FALSE,", "    bold_headings = FALSE,", "    n_text = TRUE,",
                                "    hr_cell = \"{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})\",",
                                "    conf_level = 0.95,", "    axis_title_width = 50", "  )", ")"))
  expect_false(any(grepl("km_fit", code, fixed = TRUE)))
  expect_true(isTRUE(attr(.content_fig_code_out(o), "ard")))
})

test_that("the programs run on fictional data to a ggplot", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("broom.helpers")
  d <- sfc_adtte()
  # KM: adtte_sub from the data part, the ARD's BIGN
  code <- tfl_content_code(tfl_template_resolve(sfc_km(), study = sfc_study))
  env <- new.env(parent = globalenv())
  env$adtte_sub <- d
  bign <- cards::ard_tabulate(d, variables = "TRT01A")
  bign$analysis_id <- "BIGN"
  env$ard <- bign
  eval(parse(text = code, keep.source = FALSE), envir = env)
  expect_s3_class(env$content, "ggplot")
  expect_no_error(ggplot2::ggplot_build(env$content))
  expect_s3_class(env$km_fit, "survfit")
  # forest: the HR ARD, a Cox model a condition row
  conds <- list(c("ALL", "ALL"), c("SEX", "F"), c("SEX", "M"))
  rows <- lapply(conds, function(cnd) {
    sub <- if (cnd[[1L]] == "ALL") d else d[d[[cnd[[1L]]]] == cnd[[2L]], , drop = FALSE]
    a <- cardx::ard_regression(
      survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = sub), exponentiate = TRUE)
    a$group1 <- "subgroup"
    a$group1_level <- list(cnd[[1L]])
    a$group2 <- "subgroup_lvl"
    a$group2_level <- list(cnd[[2L]])
    as.data.frame(a)
  })
  hr <- do.call(rbind, rows)
  hr$analysis_id <- "HR"
  env2 <- new.env(parent = globalenv())
  env2$ard <- hr
  eval(parse(text = tfl_content_code(tfl_template_resolve(sfc_forest(), study = sfc_study)),
             keep.source = FALSE), envir = env2)
  expect_s3_class(env2$content, "ggplot")
  expect_no_error(ggplot2::ggplot_build(env2$content))
  expect_identical(nrow(env2$content$data), 3L)
})

test_that("tfl_content_run() runs a series figure report's program on the objects it reads", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  skip_if_not_installed("cards")
  d <- sfc_adtte()
  bign <- cards::ard_tabulate(d, variables = "TRT01A")
  bign$analysis_id <- "BIGN"
  o <- tfl_template_resolve(sfc_km(), study = sfc_study)
  p <- tfl_content_run(o, list(adtte_sub = d, ard = bign))
  expect_s3_class(p, "ggplot")
})

test_that("a content function's card takes its own arguments, and is the content alone", {
  o <- tfl_template_resolve(sfc_km(), study = sfc_study)
  o$content[[1L]]$args$nonesuch <- 1
  expect_error(tfl_content_code(o), "km_curves\\(\\) takes no argument nonesuch")
  o <- tfl_template_resolve(sfc_km(), study = sfc_study)
  o$content <- c(o$content, list(list(theme = list())))
  expect_error(tfl_content_code(o), "is that card alone in `content:`")
})

test_that("km_simple's legend choices and y_label default are km_curves()'s", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  t <- .series_read_yaml(.template_file("tflspec_v1/f_km_fn"))
  expect_identical(t$params$legend_position$type, "enum[bottom|right|top|inside|none]")
  expect_identical(t$params$legend_position$default, "bottom")
  expect_null(t$params$legend)
  d <- sfc_adtte()
  fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d)
  p <- km_curves(fit)
  expect_identical(ggplot2::get_labs(p)$y, t$params$y_label$default)
  for (lg in c("inside", "bottom", "right", "top", "none")) {
    expect_no_error(ggplot2::ggplot_build(km_curves(fit, params = list(legend_position = lg))))
  }
})

# ---- axis_title_width (tflspec#603-4, canon 11-28) ---------------------------------

sfc_t90 <- "Mean Change from Baseline in Diastolic Blood Pressure (mmHg) with 95% Confidence Intervals"
sfc_t90_50 <- "Mean Change from Baseline in Diastolic Blood\nPressure (mmHg) with 95% Confidence Intervals"

# km_simple with more arguments (lines, as written)
sfc_km_with <- function(...) {
  sfc_report(c(
    "id: F-1", "kind: figure", "label: Kaplan-Meier",
    "template:", "  name: tflspec_v1/f_km_fn", "  population: FAS", "  param: OS",
    "  by: TRT01A", "  time_unit: months", paste0("  ", c(...))))
}

# a params line of the call as the program writes it
sfc_line <- function(name, value, last = FALSE) {
  v <- if (is.character(value)) encodeString(value, quote = "\"") else format(value)
  paste0("    ", name, " = ", v, if (!last) ",")
}

test_that("SR0157 km_simple writes a long axis title wrapped at axis_title_width, the study's figure style's by default", {
  o <- tfl_template_resolve(sfc_km_with(sprintf("y_label: \"%s\"", sfc_t90)), study = sfc_study)
  expect_identical(attr(o, "args")$axis_title_width, 50)
  code <- tfl_content_code(o)
  # the program shows the title as drawn: "\n" inside the literal
  expect_true(sfc_line("y_label", sfc_t90_50) %in% code)
  expect_true(sfc_line("axis_title_width", 50) %in% code)
  expect_true(sfc_line("x_label", "Time ({time_unit})") %in% code)
  expect_no_error(parse(text = code, keep.source = FALSE))
  # a short title as written; the default too
  code <- tfl_content_code(tfl_template_resolve(sfc_km(), study = sfc_study))
  expect_true(sfc_line("y_label", "Survival Probability") %in% code)
  expect_true(sfc_line("axis_title_width", 50) %in% code)
  # the report's own width
  code <- tfl_content_code(tfl_template_resolve(
    sfc_km_with(sprintf("y_label: \"%s\"", sfc_t90), "axis_title_width: 30"), study = sfc_study))
  expect_true(sfc_line("axis_title_width", 30) %in% code)
  expect_true(sfc_line("y_label", paste("Mean Change from Baseline in", "Diastolic Blood Pressure",
                                        "(mmHg) with 95% Confidence", "Intervals", sep = "\n")) %in% code)
  # the study's figure style: its axis_title_width is the default
  st <- structure(sfc_study, figure_style = list(settings = list(
    list(key = "axis_title_width", value = "40"))))
  o <- tfl_template_resolve(sfc_km_with(sprintf("y_label: \"%s\"", sfc_t90)), study = st)
  expect_identical(attr(o, "args")$axis_title_width, 40)
  expect_identical(attr(o, "origins")[["axis_title_width"]], "study")
  code <- tfl_content_code(o)
  expect_true(sfc_line("axis_title_width", 40) %in% code)
  expect_true(sfc_line("y_label", tflspec:::.fig_wrap_title(sfc_t90, 40)) %in% code)
})

test_that("km_simple's axis_title_width: !unset keeps the title one line, and says so to km_curves()", {
  o <- tfl_template_resolve(sfc_km_with(sprintf("y_label: \"%s\"", sfc_t90), "axis_title_width: !unset"),
                            study = sfc_study)
  code <- tfl_content_code(o)
  expect_true(sfc_line("y_label", sfc_t90) %in% code)
  # (written NULL: left out, km_curves() would wrap at its default)
  expect_true("    axis_title_width = NULL," %in% code)
  expect_false(any(grepl("\\n", code, fixed = TRUE)))
  # the code SPEC the report is: the figure's arguments keep it
  expect_true("axis_title_width" %in% names(.fig_content_key(o)$args))
  expect_null(.fig_content_key(o)$args$axis_title_width)
})

test_that("km_curves() and forest_hr() wrap their axis titles at axis_title_width; NULL: no wrap", {
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  d <- sfc_adtte()
  fit <- ggsurvfit::survfit2(ggsurvfit::Surv_CNSR(AVAL, CNSR) ~ TRT01A, data = d)
  y_of <- function(p) ggplot2::get_labs(p)$y
  expect_identical(y_of(km_curves(fit, params = list(y_label = sfc_t90))), sfc_t90_50)
  expect_identical(y_of(km_curves(fit, params = list(y_label = sfc_t90, axis_title_width = 50))), sfc_t90_50)
  expect_identical(y_of(km_curves(fit, params = list(y_label = sfc_t90, axis_title_width = NULL))), sfc_t90)
  expect_identical(y_of(km_curves(fit, params = list(y_label = sfc_t90, axis_title_width = tfl_unset()))),
                   sfc_t90)
  # what the program wrote wrapped is drawn the same
  expect_identical(y_of(km_curves(fit, params = list(y_label = sfc_t90_50))), sfc_t90_50)
  expect_identical(y_of(km_curves(fit, params = list(y_label = "Survival Probability"))),
                   "Survival Probability")
  x <- ggplot2::get_labs(km_curves(fit, params = list(time_unit = "months", x_label = paste(
    "Time from Randomization to Death from Any Cause ({time_unit})"), axis_title_width = 30)))$x
  expect_identical(x, "Time from Randomization to\nDeath from Any Cause (Months)")
  expect_error(km_curves(fit, params = list(axis_title_width = 0)), "positive whole number")
})
