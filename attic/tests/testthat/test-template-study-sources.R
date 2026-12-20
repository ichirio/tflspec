# Moved out of tests/testthat/test-template-study-sources.R (attic).

# A template parameter's value from the study standard: the report's
# population, the study's treatment (tfl_param(study = ))

# tflspec's adtte: ggsurvfit's, attached by an earlier test, has no TRT01A
# (under devtools::test() the helpers' copy is behind it)
adtte <- tflspec::adtte

# the sample study, its study.yml saying the treatment
ss_study <- function(treatment = "TRT01P", env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"),
                       full.names = TRUE), d, recursive = TRUE)
  if (!is.null(treatment)) {
    write_study_yml(d, c("study_id: SS-1", "settings:", paste0("  treatment: ", treatment)))
  }
  copy_series_templates(d, series = "tflspec_v1")
  tfl_read_study_spec(d)
}
ss_resolve <- function(name, args, s, population = "SAF") {
  o <- tfl_output("T-9", "table", template = c(list(name = name), args))
  # (a set the report's data says beside the template's argument: written twice)
  if (!is.null(args$population) && !identical(args$population, population)) {
    o$data <- list(source = "code", population = population)
  } else {
    o <- tfl_set_report_set(o, population)
  }
  tfl_resolve_output(o, s)
}


ss_an <- function(ro, id) Filter(function(a) identical(a$id, id), ro$ard$analyses)[[1L]]

test_that("study.yml's settings: treatment: the templates' by", {
  s <- ss_study("TRT01P")
  ro <- ss_resolve("hierarchical", ae_soc_args(), s)
  expect_identical(ss_an(ro, "AE")$by, "TRT01P")
  # the report's own by wins
  ro <- suppressMessages(ss_resolve("hierarchical", ae_soc_args(by = "SEX"), s))
  expect_identical(ss_an(ro, "AE")$by, "SEX")
  # demog, summary, disposition, ae_overview, param_change: `by` is required, never the
  # study's treatment (canon 1.14)
  for (nm in c("summary", "disposition", "ae_overview", "param_change")) {
    expect_null(tfl_template_params(nm)$by$study, info = nm)
  }
  expect_error(ss_resolve("summary", list(continuous = "AGE"), s), "needs 'by'")
  expect_error(ss_resolve("demog", list(continuous = "AGE"), s), "needs 'by'")
  ro <- ss_resolve("demog", list(continuous = "AGE", by = "TRT01A"), s)
  expect_identical(ss_an(ro, "CONT")$by, "TRT01A")
  expect_null(tfl_template_params("demog")$by$study)
  # a required treatment argument with no default (a figure's group, km's
  # by) is the report's to write: the study's treatment does not fill it,
  # and not written it stops (canon 1.14, 1.15)
  for (nm in c("forest_hr", "mean_se", "mean_ci")) {
    expect_null(tfl_template_params(nm)$group$study, info = nm)
  }
  expect_null(tfl_template_params("km")$by$study)
  fig <- function(name, args) tfl_resolve_output(tfl_set_report_set(tfl_output("F-9", "figure",
                                                            template = c(list(name = name), args)), "SAF"), s)
  expect_error(fig("forest_hr", list(param = "PFS", population = "SAF")), "needs 'group'")
  expect_error(fig("km", list(param = "PFS")), "needs 'by'")
  # (a table template's `by` with a default: the study's treatment, as before)
  expect_identical(ss_an(ss_resolve("hierarchical", ae_soc_args(), ss_study("TRT01P")), "AE")$by, "TRT01P")
})

test_that("tfl_test_templates(): the analysis set or the treatment with no study source", {
  expect_false(any(grepl("no study source", tfl_test_templates()$status)))
  d <- .tpl_get("summary", "test")
  p <- c(d$params, list(tfl_param("arm", "ARM", type = "vars", study = NULL)))
  suppressMessages(tfl_template("ss_arm", "table", "summary", params = p, body = d$body,
                                example = list(population = "SAF")))
  on.exit(rm("ss_arm", envir = .tpl_registry))
  r <- tfl_test_templates("ss_arm")
  expect_identical(r$status[r$param %in% "arm"], "no study source (population / treatment)")
  # (summary's `by` reads no study value: canon 1.14)
  expect_null(tfl_template_params("ss_arm")$by$study)
})

test_that("the report's population: the template's population, written in its program", {
  s <- ss_study(NULL)
  ro <- ss_resolve("hierarchical", ae_soc_args(), s)
  expect_identical(attr(ro, "template")$args$population, "SAF")
  # (the set is the report's, A2-T: no study default)
  expect_false("population" %in% attr(ro, "template")$study)
  code <- tfl_content_code(ro, pipe = "|>")
  expect_match(paste(code, collapse = "\n"), "\"hierarchical\",", fixed = TRUE)
  expect_match(paste(code, collapse = "\n"), "population = \"SAF\"", fixed = TRUE)
  # the report's own argument and another set (tfl_set_report_set()): the set is
  # written twice (A2-T Q6), an error
  expect_error(ss_resolve("hierarchical", ae_soc_args(population = "SCRF"), s), "the set is written twice")
  ro2 <- ss_resolve("hierarchical", ae_soc_args(population = "SCRF"), s, population = "SCRF")
  expect_identical(attr(ro2, "template")$args$population, "SCRF")
  # demog: its set parameter (A2-T Q2), the report's set written by tfl_set_report_set()
  ro3 <- ss_resolve("demog", list(by = "TRT01A", continuous = "AGE"), s)
  expect_identical(attr(ro3, "template")$args$population, "SAF")
  expect_error(ss_resolve("demog", list(by = "TRT01A", continuous = "AGE", population = "SCRF"), s),
               "the set is written twice")
})

test_that("study.yml's settings: sd_missing: what prints for a missing SD; the report's argument wins (#673)", {
  mark <- function(ro) {
    cl <- Filter(function(i) identical(i$fn, "plan_cells"), ro$content)[[1L]]$args$continuous
    cl[["Mean (SD)"]]
  }
  dm <- list(by = "TRT01A", continuous = "AGE")
  s <- ss_study("TRT01P")
  s$study$settings$sd_missing <- "NA"
  ro <- ss_resolve("demog", dm, s)
  expect_identical(attr(ro, "template")$args$sd_missing, "NA")
  expect_true("sd_missing" %in% attr(ro, "template")$study)
  expect_identical(mark(ro), c("{mean} ({sd})", "{mean} (NA)"))
  # the report's template: args: wins, and says so
  expect_message(ro2 <- ss_resolve("demog", c(dm, list(sd_missing = "")), s),
                 "overrides the study standard \\(settings.sd_missing\\)")
  expect_identical(mark(ro2), c("{mean} ({sd})", "{mean}"))
  # param_change too
  pc <- list(data = "ADLB", by = "TRT01A", params = "ALT")
  expect_identical(mark(ss_resolve("param_change", pc, s)), c("{mean} ({sd})", "{mean} (NA)"))
  expect_identical(mark(suppressMessages(ss_resolve("param_change", c(pc, list(sd_missing = "~")), s))),
                   c("{mean} ({sd})", "{mean} (~)"))
  # no setting: the template's `-`
  expect_identical(mark(ss_resolve("demog", dm, ss_study(NULL))), c("{mean} ({sd})", "{mean} (-)"))
  # a setting with braces stops
  s$study$settings$sd_missing <- "{sd}"
  expect_error(ss_resolve("demog", dm, s), "sd_missing")
})

test_that("km: the analysis set is the data's, no step keeps it; one the study does not define stops", {
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(d)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"),
                       full.names = TRUE), d, recursive = TRUE)
  writeLines(c("populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\""),
             file.path(d, "data.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  s <- tfl_read_study_spec(d)
  o <- tfl_set_report_set(tfl_output("F-9", "figure",
                  template = list(name = "km", param = "PFS", by = "TRT01A",
                                                                risk_table = FALSE, median_line = FALSE,
                                                                pvalue = FALSE)), "SAF")
  ro <- tfl_resolve_output(o, s)
  st <- ro$data$steps
  # (A2: one rule -- the report program makes the set's subjects and joins
  # the records to them; the template's data says the set, no step of it)
  expect_identical(ro$data$population, "SAF")
  expect_length(Filter(function(x) identical(x$how, "semi"), st), 0L)
  expect_false(any(vapply(st, function(x) identical(x$step, "flag"), NA)))
  expect_identical(tfl_template_to_spec(o, s)$data$population, "SAF")
  # the design form: the designer's layers, the settings in `plot:`; the
  # report's own items after the layers, its own settings over the template's
  o2 <- o
  o2$content <- list(tfl_item("geom_hline", list(yintercept = 0.5)),
                     tfl_item("labs", list(y = "P")))
  o2$plot <- list(y_by = 0.25)
  r2 <- tfl_resolve_output(o2, s)
  expect_identical(vapply(r2$content, `[[`, "", "fn"),
                   c("km_curve", "censor_mark", "geom_hline", "labs"))
  expect_identical(r2$plot[c("x_label", "y_by")], list(x_label = "Time (Months)", y_by = 0.25))
  fd <- .fig_design_of_output(r2)
  expect_identical(fd$layers[[3L]][c("layer", "fn")], list(layer = "call", fn = "geom_hline"))
  expect_identical(fd$plot$add[[1L]]$fn, "labs")
  expect_identical(tfl_template_to_spec(o2, s)$plot$x_label, "Time (Months)")
  # a left join still needs its variables
  left <- list(list(step = "read", dataset = "ADTTE"), list(step = "join", dataset = "ADSL"))
  expect_true(any(tfl_check_fig_design(tfl_fig_design(data = left))$field %in% "vars"))
  # an id the study does not define
  o <- tfl_set_report_set(o, "ITT")
  expect_error(tfl_resolve_output(o, s), "population ITT is not in `populations`")
  # a study that defines none stops too, as a table's analysis data does
  s$data$populations <- NULL
  o <- tfl_set_report_set(o, "SAF")
  expect_error(tfl_resolve_output(o, s), "population SAF is not in `populations`")
})
