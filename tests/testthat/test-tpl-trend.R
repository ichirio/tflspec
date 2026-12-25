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

test_that("SR0978 f_trend's figure reads the ARD: ard_stats() of the parameter's value by group and x", {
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

test_that("SR0981 SR0982 SR0983 f_trend's options: log y, no N table, a continuous x, other statistics", {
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

test_that("SR0985 f_trend: population, from, param, by and value are required (canon 12-11)", {
  for (p in c("population", "from", "param", "by", "value")) {
    tpl <- tr_tpl[!startsWith(tr_tpl, paste0("  ", p, ":"))]
    expect_error(tr_resolve(tpl), p, info = p)
  }
})

test_that("SR0977 f_trend on two arms and on one: its ARD as dplyr's, its RTF", {
  bds_skip()
  skip_if_not_installed("patchwork")
  for (one in c(FALSE, TRUE)) {
    d <- bds_study(withr::local_tempdir(), one_arm = one)
    r <- bds_run(d, "F-1", tr_report("F-1", tr_tpl))
    expect_identical(unique(r$ard$analysis_id), "SYSBP")
    got <- bds_helpers()$ard_stats(r$ard, "SYSBP", variable = "CHG", stats = c("N", "mean", "mean_lcl"),
                                   by = c("TRT01A", "AVISIT"))
    want <- bds_direct("SYSBP", "CHG", one_arm = one)
    got <- got[order(as.character(got$TRT01A), as.character(got$AVISIT)), ]
    want <- want[order(want$TRT01A, want$AVISIT), ]
    expect_identical(as.integer(got$N), want$N, info = one)
    expect_equal(got$mean, want$mean, info = one)
    expect_equal(got$mean_lcl, want$mean_lcl, info = one)
    expect_true(file.exists(r$rtf), info = one)
  }
})

test_that("SR0979 f_trend draws t_by_visit's ARD: the same analyses (a parameter each)", {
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

test_that("SR1233 SR1234 SR1235 SR1236 SR1237: the axes' range, breaks, texts and titles, and the reference lines", {
  code <- tr_code(tr_tpl)
  # (no axis setting: a discrete x's and the N table's groups' only scales are
  # their values' labels from the code lists, SR1322)
  expect_false(grepl("coord_cartesian|scale_y_(continuous|log10)|scale_x_continuous|geom_hline|axis.text.x", code))
  expect_match(code, 'scale_x_discrete(labels = tfl_code_labels("AVISIT"))', fixed = TRUE)
  code <- tr_code(c(tr_tpl, "  y_min: 0", "  y_breaks: [0, 5, 10]", "  ref_y: [0, 8]", "  x_angle: 45",
                    "  y_label: A title of more than thirty characters here", "  axis_title_width: 30"))
  expect_match(code, "coord_cartesian(ylim = c(0, NA))", fixed = TRUE)
  expect_match(code, "scale_y_continuous(breaks = c(0, 5, 10))", fixed = TRUE)
  expect_match(code, "geom_hline\\(\\s*yintercept = c\\(0, 8\\)")
  # the line's look is the figure style's, read by the program (SR1236), no value written in it
  flat <- gsub("\\s+", " ", gsub("\\(\\s+", "(", code))
  expect_match(flat, paste0("geom_hline(yintercept = c(0, 8), colour = tfl_setting(\"ref_line_colour\"), ",
                            "linetype = tfl_setting(\"ref_linetype\"), linewidth = tfl_num(\"ref_line_width\")"), fixed = TRUE)
  expect_match(code, "axis.text.x = element_text(angle = 45, hjust = 1)", fixed = TRUE)
  expect_match(code, "A title of more than thirty\\ncharacters here", fixed = TRUE)
  # the breaks of a log axis, and of a continuous x (a discrete one has its values)
  expect_match(tr_code(c(tr_tpl, "  log_y: true", "  y_breaks: [1, 10]")), "scale_y_log10(breaks = c(1, 10))",
               fixed = TRUE)
  expect_match(tr_code(c(tr_tpl, "  x: ATPTN", "  x_type: continuous", "  x_breaks: [0, 2]")),
               "scale_x_continuous(breaks = c(0, 2))", fixed = TRUE)
  expect_false(grepl("scale_x_continuous", tr_code(c(tr_tpl, "  x_breaks: [0, 2]"))))
})

test_that("SR1238 SR1239 SR1240 SR1242: the groups' shapes and line types, the N in the legend, the limits' form", {
  code <- tr_code(c(tr_tpl, "  shapes: {Drug X: triangle, Control: square}", "  linetypes: {Drug X: solid, Control: dashed}",
                    "  interval: ribbon", "  legend_n: true"))
  expect_match(code, "shape = TRT01A", fixed = TRUE)
  expect_match(code, "linetype = TRT01A", fixed = TRUE)
  # (the shapes are keyed by the groups: tfl_group_keys() takes a value or a label)
  expect_match(code, "scale_shape_manual\\(\\s*values = tfl_group_keys\\(x = c\\(`?\"?Drug X")
  expect_match(code, "scale_linetype_manual(", fixed = TRUE)
  expect_match(code, "labels = tfl_legend_n(ard, \"TRT01A\")", fixed = TRUE)
  expect_match(code, "geom_ribbon(", fixed = TRUE)
  expect_false(grepl("geom_errorbar", code))
  o <- tr_resolve(c(tr_tpl, "  legend_n: true"))
  expect_true("BIGN" %in% vapply(o$ard$analyses, `[[`, "", "id"))
  code <- tr_code(c(tr_tpl, "  interval: none"))
  expect_false(grepl("geom_errorbar|geom_ribbon", code))
  expect_match(code, "y = \"Mean\"", fixed = TRUE)
})

test_that("SR1241 SR1264: conf_level is the level of the mean's limits, in the ARD and the title", {
  args <- function(...) as.character(tr_resolve(c(tr_tpl, ...))$ard$analyses[[1L]]$args %||% "")
  expect_identical(args("  conf_level: 0.9"), "conf.level = 0.9")
  # (a statistic that has no level takes none)
  expect_identical(args("  conf_level: 0.9", "  lower: p25", "  upper: p75"), "")
  expect_match(tr_code(c(tr_tpl, "  conf_level: 0.9")), "y = \"Mean (90% CI)\"", fixed = TRUE)
  # (SR1264: percent, no trailing zeros)
  expect_match(tr_code(c(tr_tpl, "  conf_level: 0.975")), "y = \"Mean (97.5% CI)\"", fixed = TRUE)
  bds_skip()
  skip_if_not_installed("patchwork")
  d <- bds_study(withr::local_tempdir())
  r <- bds_run(d, "F-1", tr_report("F-1", c(tr_tpl, "  conf_level: 0.9")), rtf = FALSE)
  got <- bds_helpers()$ard_stats(r$ard, "SYSBP", variable = "CHG", stats = c("mean_lcl", "mean_ucl"),
                                 by = c("TRT01A", "AVISIT"))
  sl <- tflspec::adsl
  x <- bds_advs()
  x <- x[x$PARAMCD == "SYSBP" & !is.na(x$CHG) & x$AVISIT == "CYCLE 2 DAY 1" &
           x$USUBJID %in% sl$USUBJID[sl$SAFFL %in% "Y" & sl$TRT01A %in% "Drug X"], "CHG", drop = TRUE]
  want <- as.numeric(stats::t.test(x, conf.level = 0.9)$conf.int)
  g <- got[got$TRT01A == "Drug X" & got$AVISIT == "CYCLE 2 DAY 1", ]
  expect_equal(c(g$mean_lcl, g$mean_ucl), want)
})

test_that("SR1252 SR1260: an axis title is the variable's label in the study's code lists, else its name", {
  f <- withr::local_tempfile(fileext = ".yml")
  title <- function(labels, ...) {
    writeLines(tr_report("F-1", c(tr_tpl, ...)), f)
    o <- tfl_template_resolve(.series_read_yaml(f), study = structure(list(), variable_labels = labels))
    sub(".*labs\\(x = \"([^\"]+)\".*", "\\1", gsub("\\s+", " ", paste(tfl_content_code(o), collapse = "\n")))
  }
  expect_identical(title(c(AVISIT = "Analysis Visit")), "Analysis Visit")
  expect_identical(title(c(AVAL = "Analysis Value")), "AVISIT")
  expect_identical(title(c(AVISIT = "Analysis Visit"), "  x_label: Visit"), "Visit")
})

test_that("SR1311: ref_x draws vertical reference lines, as ref_y's", {
  expect_false(grepl("geom_vline", tr_code(tr_tpl)))
  code <- tr_code(c(tr_tpl, "  ref_x: [1.5, 3]"))
  expect_match(code, "geom_vline\\(\\s*xintercept = c\\(1.5, 3\\)")
  expect_match(code, "tfl_setting(\"ref_line_colour\")", fixed = TRUE)
})

test_that("SR1243 f_trend: x_min and x_max give the x axis's shown range", {
  code <- tr_code(c(tr_tpl, "  x: ATPTN", "  x_type: continuous", "  x_min: 1", "  x_max: 3"))
  expect_match(code, "xlim = c(1, 3)", fixed = TRUE)
  expect_false(grepl("xlim", tr_code(c(tr_tpl, "  x: ATPTN", "  x_type: continuous")), fixed = TRUE))
})
