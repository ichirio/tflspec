# tflspec_v1/f_trend: an estimate and its limits over an ordered x, a
# line a group, drawn from the ARD (never computed in the figure); the N
# table under the x axis (canon 12-11).  The package's sample data
# (fictional) only; the study: helper-tpl-bds.R.
# Spec: tfl_dev spec/tflspec/03-series-tflspec-v1.md 3-25, SR0977-SR0987.

tr_report <- function(id, tpl) {
  c(paste0("id: ", id), "kind: figure", "label: Vital signs, mean change",
    "template:", "  name: tflspec_v1/f_trend", tpl)
}

tr_tpl <- c("  population: SAF", "  from: ADVS", "  param: SYSBP", "  by: TRT01A", "  value: CHG")

tr_resolve <- function(tpl) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(tr_report("F-1", tpl), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

tr_code <- function(tpl) paste(tfl_content_code(tr_resolve(tpl)), collapse = "\n")

test_that("f_trend's figure reads the ARD: ard_stats() of the parameter's value by group and x", {
  o <- tr_resolve(tr_tpl)
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(as.character(r$rec_sub$where), "PARAMCD == \"SYSBP\"")
  a <- o$ard$analyses[[1L]]
  expect_identical(a$id, "TREND")
  code <- tr_code(tr_tpl)
  expect_match(code, paste0("ard_stats(ard, \"SYSBP\", variable = \"CHG\", ",
                            "stats = c(\"N\", \"mean\", \"mean_lcl\", \"mean_ucl\"), ",
                            "by = c(\"TRT01A\", \"AVISIT\"))"), fixed = TRUE)
  # nothing computed in the figure: no summarise, no mean()
  expect_false(grepl("summarise|mean\\(", code))
  expect_match(code, "factor(AVISIT, levels = unique(AVISIT))", fixed = TRUE)
  expect_match(code, "geom_errorbar", fixed = TRUE)
  expect_match(code, "y = \"Mean (95% CI)\"", fixed = TRUE)
  # the N table under it
  expect_match(code, "wrap_plots(p_trend, p_n", fixed = TRUE)
  expect_false(grepl("scale_y_log10", code, fixed = TRUE))
})

test_that("f_trend's options: log y, no N table, a continuous x, other statistics", {
  code <- tr_code(c(tr_tpl, "  log_y: true", "  n_table: false", "  x: ATPTN", "  x_type: continuous",
                    "  estimate: geo_mean", "  lower: geo_lcl", "  upper: geo_ucl"))
  expect_match(code, "scale_y_log10()", fixed = TRUE)
  expect_false(grepl("p_n|geom_text", code))
  expect_match(code, "as.numeric(ATPTN)", fixed = TRUE)
  expect_match(code, "c(\"N\", \"geo_mean\", \"geo_lcl\", \"geo_ucl\")", fixed = TRUE)
  expect_match(code, "y = \"geo_mean\"", fixed = TRUE)
})

test_that("SR0986: the y title says the 95% CI for the default statistics only, else the estimate's name", {
  title <- function(...) {
    code <- tr_code(c(tr_tpl, ...))
    sub(".*labs\\(x = [^,]+, y = \"([^\"]+)\".*", "\\1", gsub("\\s+", " ", code))
  }
  expect_identical(title(), "Mean (95% CI)")
  expect_identical(title("  lower: min", "  upper: max"), "mean")
  expect_identical(title("  upper: max"), "mean")
  expect_identical(title("  lower: min"), "mean")
  expect_identical(title("  lower: min", "  upper: max", "  y_label: Mean (range)"), "Mean (range)")
})

test_that("f_trend: population, from, param, by and value are required (canon 12-11)", {
  for (p in c("population", "from", "param", "by", "value")) {
    tpl <- tr_tpl[!startsWith(tr_tpl, paste0("  ", p, ":"))]
    expect_error(tr_resolve(tpl), p, info = p)
  }
})

test_that("f_trend on two arms and on one: its ARD as dplyr's, its RTF", {
  bds_skip()
  skip_if_not_installed("patchwork")
  for (one in c(FALSE, TRUE)) {
    d <- bds_study(withr::local_tempdir(), one_arm = one)
    r <- bds_run(d, "F-1", tr_report("F-1", tr_tpl))
    expect_identical(unique(r$ard$analysis_id), "SYSBP")
    got <- bds_helpers()$ard_stats(r$ard, "SYSBP", variable = "CHG", stats = c("N", "mean", "mean_lcl"),
                                   by = c("TRT01A", "AVISIT"))
    want <- bds_direct("SYSBP", "CHG", one_arm = one)
    got <- got[order(got$TRT01A, got$AVISIT), ]
    want <- want[order(want$TRT01A, want$AVISIT), ]
    expect_identical(as.integer(got$N), want$N, info = one)
    expect_equal(got$mean, want$mean, info = one)
    expect_equal(got$mean_lcl, want$mean_lcl, info = one)
    expect_true(file.exists(r$rtf), info = one)
  }
})

test_that("f_trend draws t_by_visit's ARD: the same analyses (a parameter each)", {
  bds_skip()
  skip_if_not_installed("patchwork")
  d <- bds_study(withr::local_tempdir())
  bv <- bds_run(d, "T-1", c("id: T-1", "kind: table", "label: Vital signs by visit", "template:",
                            "  name: tflspec_v1/t_by_visit", "  population: SAF", "  from: ADVS",
                            "  param: [SYSBP, WEIGHT]", "  by: [TRT01A]"), rtf = FALSE)
  f <- file.path(d, "spec", "outputs", "F-1.yml")
  writeLines(tr_report("F-1", tr_tpl), f)
  o <- tfl_template_to_spec(tfl_read_output(f), tfl_read_study_spec(d))
  ard <- bv$ard[bv$ard$analysis_id != "BIGN", , drop = FALSE]
  st <- tfl_read_study_spec(d)
  p <- tfl_content_run(tfl_resolve_output(o, st), list(ard = ard), study = st)
  expect_s3_class(p, "patchwork")
  dat <- p[[1L]]$data
  expect_setequal(unique(dat$TRT01A), c("Drug X", "Control"))
  expect_false("BASELINE" %in% dat$AVISIT)
})
