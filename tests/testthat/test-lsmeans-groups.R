# Adjusted means (lsmeans, lsmeans_diff): the groups and the other factors of
# the model, said by the program and by tfl_check_spec() (SR1500, SR1501)

lsg_data <- data.frame(
  USUBJID = sprintf("S%02d", 1:24), TRT = rep(c("Placebo", "Low", "High"), 8), AVISIT = rep(c("Week 1", "Week 2"), each = 12),
  BASE = as.numeric(1:24), CHG = c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3, 2, 3, 8, 4, 6, 2, 6, 4))

test_that("SR1500: lsmeans_diff with three groups stops, naming them and the way through regression", {
  h <- .helpers_env()$two_groups
  expect_error(h(lsg_data, "TRT", "DIFF"), "DIFF: lsmeans_diff gives one difference.*TRT has 3 here: High, Low, Placebo.*method: adjusted_means")
  two <- lsg_data[lsg_data$TRT != "Low", ]
  expect_identical(h(two, "TRT", "DIFF"), two)
})

test_that("SR1501: lsmeans averaged over another factor warns and names it; a numeric covariate says nothing", {
  h <- .helpers_env()$means_over
  expect_warning(x <- h(lsg_data, "TRT", c("AVISIT", "BASE"), "LSM"), "LSM: the adjusted means of TRT are averages over the 2 levels of AVISIT")
  expect_identical(x, lsg_data)
  expect_no_warning(h(lsg_data, "TRT", "BASE", "LSM"))
})

test_that("SR1500 SR1501: the model of a row: its group and its other variables, not those of a covariance term", {
  m <- function(args) .lsmeans_model(list(method = "lsmeans", args = args))[c("group", "others")]
  expect_identical(m("formula = CHG ~ TRT * AVISIT + BASE + us(AVISIT | USUBJID), method = \"mmrm\""),
                   list(group = "TRT", others = c("AVISIT", "BASE")))
  expect_identical(m("formula = CHG ~ BASE + TRT + (1 | USUBJID), primary_covariate = \"TRT\""), list(group = "TRT", others = "BASE"))
  expect_null(.lsmeans_model(list(method = "regression", args = "formula = CHG ~ TRT")))
})

test_that("SR1500 SR1501: the run stops or warns, and tfl_check_spec() says it before", {
  skip_on_cran()
  for (p in c("haven", "cardx", "emmeans")) skip_if_not_installed(p)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  sl <- data.frame(STUDYID = "LG", USUBJID = lsg_data$USUBJID, SAFFL = "Y", TRT01A = lsg_data$TRT, TRT01P = lsg_data$TRT,
                   SEX = rep(c("F", "M"), each = 12), AGE = lsg_data$BASE + 40, CHG = lsg_data$CHG)
  haven::write_xpt(sl, file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "LG-1"))
  copy_series_templates(d, paste0("tflspec_v1/", c("page_standard", "style_table")))
  rep1 <- function(id, method, formula) writeLines(c(
    "spec_version: 3", paste("id:", id), "kind: table", "label: Adjusted means",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}", "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
    "analysis:", paste0("  - {id: LSM, label: LS, method: ", method, ", data: adsl_sub, args: !r 'formula = ", formula, ", method = \"lm\"'}"),
    "content:", "  - table_plan: {cols: [], rows: {level: variable_level}}"), file.path(d, "spec", "outputs", paste0(id, ".yml")))
  rep1("L1", "lsmeans_diff", "CHG ~ TRT01A + AGE")
  rep1("L2", "lsmeans", "CHG ~ TRT01A + SEX + AGE")
  rep1("L3", "lsmeans", "CHG ~ TRT01A + AGE")
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  ck <- ck[grepl("adjusted means of|lsmeans_diff gives", ck$message), ]
  expect_identical(ck$output_id, c("L1", "L2"))
  expect_identical(ck$level, c("error", "warning"))
  run <- function(id) suppressMessages(tfl_run_output(file.path(d, "spec", "outputs", paste0(id, ".yml")), dir = d))
  expect_error(suppressWarnings(run("L1")), "TRT01A has 3 here")
  # (the ARD's warning: this bare report has no heading N, so its page is not made)
  expect_true(any(grepl("averages over the 2 levels of SEX", capture_warnings(try(run("L2"), silent = TRUE)))))
})
