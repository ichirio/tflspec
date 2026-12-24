# Cells only place statistics (canon 11-10; spec 5-11-12, SR0423): a cell
# template naming a statistic the ARD lacks for its rows stops the build,
# naming the report, the cell argument, the token and the statistics the ARD
# has.  And the study's route of an added statistic (spec 3-9-4-1, SR0734):
# the study's ard_statistics.yml is read, the program writes tfl_stats, a cell
# using the statistic is not stopped.

cv_ard <- function() {
  skip_if_not_installed("cards")
  cards::ard_stack(cards::ADSL, .by = ARM,
    cards::ard_summary(variables = AGE, statistic = ~ cards::continuous_summary_fns(c("N", "mean", "sd"))),
    cards::ard_tabulate(variables = SEX))
}
cv_out <- function(...) {
  tfl_output("T-1", "table", template = NULL, content = list(
    tfl_item("normalize_ard", list()),
    tfl_item("table_plan", list(cols = "ARM", rows = list(group = "variable"))),
    tfl_item("plan_cells", list(...))))
}

test_that("a categorical cell naming p25 stops: report, argument, token, the ARD's statistics", {
  e <- expect_error(tfl_content_run(cv_out(categorical = "{n} ({p25})"), cv_ard()))
  m <- conditionMessage(e)
  expect_match(m, "Report T-1", fixed = TRUE)
  expect_match(m, "plan_cells(categorical)", fixed = TRUE)
  expect_match(m, "{p25}", fixed = TRUE)
  expect_match(m, "the ARD has: n, N, p", fixed = TRUE)
})

test_that("a continuous cell naming a statistic the variable has not stops too", {
  e <- expect_error(tfl_content_run(cv_out(continuous = c(Q1 = "{p25}"), categorical = "{n}"), cv_ard()))
  expect_match(conditionMessage(e), "plan_cells(continuous) names {p25}, which the ARD has not for AGE", fixed = TRUE)
})

test_that("statistics the ARD has, a label token and a fallback template pass", {
  ok <- cv_out(continuous = c("Mean (SD)" = "{mean:.1f} ({sd:.2f})", N = "{N}"),
               categorical = c("{n} ({p25})", "{.label}: {n} ({p:.1f%})"))
  expect_s3_class(tfl_content_run(ok, cv_ard()), "table_plan")
  expect_s3_class(tfl_content_run(cv_out(default = "{N}"), cv_ard()), "table_plan")
})

cv_study <- function(env = parent.frame()) {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "CV-01"))
  copy_series_templates(d, series = "tflspec_v1")
  set_series_cards(d, c("content:", "  - normalize_ard: {}", "  - plan_cells: {categorical: \"{n} ({p})\"}",
                        "  - plan_stub: {name: row_label, before: true}"))
  set_series_page(d, list())
  d
}
cv_run <- function(d, o) {
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9", dir = d, save = FALSE))
  ro <- tfl_resolve_output(tfl_read_outputs(d)[["T-9"]], st)
  suppressMessages(tfl_content_run(ro, ard))
}
cv_demog <- function(...) {
  tfl_set_report_set(tfl_output("T-9", "table", template = c(list(
    name = "demog", population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX"), list(...))), "SAF")
}

# A variable summarised by two analyses (two contexts), one cell set placing
# both: rtfreporter fills each row from the context that has its statistics
# (n from the summary, the mean's CI from mean_ci), so the check does too
cv_two_ctx <- function(extra = NULL) {
  d <- data.frame(
    group1 = "ARM", group1_level = rep(c("Drug X", "Control"), each = 5),
    variable = "CHG", variable_level = NA,
    context = rep(c("summary", rep("mean_ci", 4)), 2),
    stat_name = rep(c("N", "estimate", "conf.low", "conf.high", "p.value"), 2),
    stat_label = NA, stringsAsFactors = FALSE)
  d$stat <- as.list(c(39, 4.9, 1.2, 8.6, 0.01, 23, -2.1, -5.0, 0.8, 0.20))
  rbind(d, extra)
}
cv_two_out <- function(...) {
  tfl_output("T-1", "table", template = NULL, content = list(
    tfl_item("normalize_ard", list()),
    tfl_item("table_plan", list(cols = "group1_level", rows = list(group = "variable"))),
    tfl_item("plan_cells", list(...))))
}

test_that("a row filled by another context of the same variable passes (#1332)", {
  ok <- cv_two_out(continuous = c(n = "{N}", "Mean (95% CI)" = "{estimate} ({conf.low}, {conf.high})",
                                  "p-value" = "{p.value}"))
  expect_s3_class(tfl_content_run(ok, cv_two_ctx()), "table_plan")
})

test_that("a statistic no context of the variable has still stops (#1332)", {
  e <- expect_error(tfl_content_run(cv_two_out(continuous = c(n = "{N}", SD = "{sd}")), cv_two_ctx()))
  expect_match(conditionMessage(e), "plan_cells(continuous) names {sd}, which the ARD has not for CHG", fixed = TRUE)
})

test_that("a statistic only another variable has still stops (#1332)", {
  age <- data.frame(group1 = "ARM", group1_level = c("Drug X", "Control"), variable = "AGE",
                    variable_level = NA, context = "summary", stat_name = "sd", stat_label = NA,
                    stringsAsFactors = FALSE)
  age$stat <- list(9.1, 8.7)
  age_n <- age; age_n$stat_name <- "N"; age_n$stat <- list(45, 45)
  e <- expect_error(tfl_content_run(cv_two_out(continuous = c(n = "{N}", SD = "{sd}")),
                                    cv_two_ctx(rbind(age, age_n))))
  m <- conditionMessage(e)
  expect_match(m, "plan_cells(continuous) names {sd}, which the ARD has not for CHG", fixed = TRUE)
  expect_no_match(m, "for AGE", fixed = TRUE)
})

# A demographics table with a p-value column: a test's rows, placed by plan_compare()
# beside the arms, are not the cells' to place (SEX's chi-square has no {N}, no {mean})
cv_pvalue <- function(d, id, extra = NULL) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "template:", "  name: tflspec_v1/t_summary",
               "  population: SAF", "  by: TRT01A", "  continuous: [AGE]", "  categorical: [SEX]", "analysis:",
               "  - {id: P_AGE, method: custom, data: adsl_sub, by: [], code: !r 'cardx::ard_stats_wilcox_test(data, by = TRT01A, variables = AGE, exact = FALSE)'}",
               "  - {id: P_SEX, method: custom, data: adsl_sub, by: [], code: !r 'cardx::ard_stats_chisq_test(data, by = TRT01A, variables = SEX)'}",
               "content:", "  - plan_compare: {p: '{p.value:.4f}'}",
               "  - plan_columns: {widths: {row_label: 40, .values: 18, p: 12}}", extra), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = id, dir = d, save = FALSE))
  list(o = tfl_template_resolve(tfl_read_output(f), study = d), st = st,
       ard = ard[setdiff(names(ard), c("output_id", "population_id"))])
}

test_that("SR0423 a p-value column beside the arms (plan_compare) is not a cell's lack: SEX by chi-square, AGE by its test; preview and program alike", {
  skip_on_cran()
  skip_if_not_installed("cardx")
  d <- cv_study()
  r <- cv_pvalue(d, "T-P1")
  page <- function(p) as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  prev <- page(tfl_content_run(r$o, r$ard, study = r$st))
  # the study's program: the content's code on the same ARD, with the study's helpers
  e <- new.env(parent = asNamespace("rtfreporter"))
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e$ard <- r$ard
  eval(parse(text = unlist(tfl_content_code(r$o, study = r$st))), e)
  expect_identical(page(e$plan), prev)
  s <- tflspec::adsl[tflspec::adsl$SAFFL %in% "Y", ]
  s[] <- lapply(s, function(v) if (is.factor(v)) as.character(v) else v)
  want <- c(sprintf("%.4f", stats::wilcox.test(AGE ~ TRT01A, data = s, exact = FALSE)$p.value),
            sprintf("%.4f", stats::chisq.test(table(s$TRT01A, s$SEX))$p.value))
  expect_identical(grep("^[0-9]", prev$p, value = TRUE), want)
})

test_that("SR0423 beside a p-value column a cell naming a statistic the ARD lacks still stops", {
  skip_on_cran()
  skip_if_not_installed("cardx")
  d <- cv_study()
  bad <- cv_pvalue(d, "T-P2", "  - plan_cells: {AGE: {Q1: '{p25:.1f}'}}")
  expect_error(tfl_content_run(bad$o, bad$ard, study = bad$st),
               "plan_cells(AGE) names {p25}, which the ARD has not for AGE", fixed = TRUE)
  # (a statistic only the test has is no statistic of the variable's own rows)
  bad <- cv_pvalue(d, "T-P3", "  - plan_cells: {categorical: '{n} ({p.value:.3f})'}")
  expect_error(tfl_content_run(bad$o, bad$ard, study = bad$st),
               "plan_cells(categorical) names {p.value}, which the ARD has not for SEX", fixed = TRUE)
})
