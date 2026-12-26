# A subject under several treatments, one after the other (`subject_from` a data
# set with a row for each treatment, `subjects_by: [USUBJID, TRTA]`): every table
# template of the series, on a study counted by hand (helper-crossover.R,
# SR1499, SR1502).  A new template is in the loop by itself (xo_templates()): it
# gets its cells here, or a line in `xo_not` that says why it can't be used so.

# each template: its arguments, its records' data row and its cells (Drug A,
# Drug B and, with `total: true`, the Total), all the rows of that label
xo_reports <- list(
  t_event = list(row = "rec_sub", args = c("  from: ADAE", "  total: true", "  events:", "    - {id: ANY, label: Any}",
                                           "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}"),
                 cells = list(Any = c("2 (50.0)", "2 (66.7)", "3 (75.0)"), Serious = c("1 (25.0)", "0", "1 (25.0)"))),
  t_hierarchy = list(row = "rec_sub", args = c("  hierarchy: [AEDECOD]", "  total: true"),
                     cells = list(Headache = c("1 (25.0)", "1 (33.3)", "2 (50.0)"), Nausea = c("1 (25.0)", "1 (33.3)", "2 (50.0)"))),
  t_ae_sev_soc_pt = list(row = "rec_sub", args = c("  hierarchy: [AEDECOD]"),
                         # (no total: with worst_var the Total column counts a subject once for each treatment, N=7)
                         cells = list(Headache = c("0", "0", "1 (25.0)", "1 (33.3)", "0", "0"),
                                      Nausea = c("0", "1 (25.0)", "0", "0", "0", "1 (33.3)"))),
  t_by_visit = list(row = "rec_sub", args = c("  from: ADLB", "  population: SAF", "  param: [ALT]"),
                    cells = list(n = c("4", "4", "3", "3"),
                                 "Mean (SD)" = c("32.50 (12.583)", "7.50 (5.000)", "40.00 (26.458)", "20.00 (17.321)"))),
  t_shift = list(row = "rec_sub", args = c("  from: ADLB", "  total: true"),
                 cells = list(NORMAL = c("2 (50.0)", "1 (25.0)", "2 (66.7)", "1 (33.3)", "3 (75.0)", "2 (50.0)"))),
  t_lab_shift_grade = list(row = "rec_sub", args = c("  param: [ALT]", "  direction: high"),
                           cells = list("Not High" = c("1 (25.0)", "2 (50.0)", "0", "0", "0", "3 (75.0)",
                                                       "1 (33.3)", "2 (66.7)", "0", "0", "0", "3 (100)"))),
  t_survival = list(row = "adtte_sub", args = c("  population: SAF", "  param: OS"),
                    cells = list("Median (95% CI)" = c("7.0 (5.0, NE)", "NE (4.0, NE)"), Events = c("2 (50.0)", "1 (33.3)"), Censored = c("2 (50.0)", "2 (66.7)"))),
  t_pk_conc = list(row = "pc_sub", args = c("  population: SAF", "  across: ATPT"), cells = list(N = c("4", "3"))),
  t_listing_summary = list(row = "rec_sub", args = c("  population: SAF", "  from: ADLB", "  across: PARAMCD"),
                           cells = list(n = c("4", "3"), "Mean (SD)" = c("32.50 (12.583)", "40.00 (26.458)")))
)

# the templates that take one record a subject: they stop, and say why
xo_not <- c(t_lab_shift = "a subject has several treatments", t_response = "a subject has several treatments")

xo_lines <- function(template, args, row) {
  c("spec_version: 3", "kind: table", "label: Crossover", "template:", paste0("  name: tflspec_v1/", template),
    "  subject_from: ADPER", "  by: [TRTA]", args, "data:", sprintf("  - {id: %s, subjects_by: [USUBJID, TRTA]}", row),
    "content: []")
}

test_that("SR1499 SR1502: a subject under two treatments, in every table template: a group by its own records, the Total once", {
  skip_on_cran()
  skip_if_not_installed("haven")
  expect_setequal(xo_templates(), c(names(xo_reports), names(xo_not)))
  d <- xo_study(withr::local_tempdir())
  for (t in names(xo_reports)) {
    o <- xo_reports[[t]]
    x <- pg_run(d, xo_lines(t, o$args, o$row), "XO")
    expect_null(x$stop, info = t)
    for (l in names(o$cells)) {
      hit <- Filter(function(r) identical(r[1L], l), x$rows)
      expect_identical(Filter(nzchar, gsub(" +", " ", unlist(lapply(hit, function(r) r[-1L])))), o$cells[[l]], info = paste(t, l))
    }
    if ("  total: true" %in% o$args) {
      expect_true(any(grepl("Total (N=4)", gsub(" +", " ", unlist(x$rows)), fixed = TRUE)), info = t)
    }
  }
  # those that take one record a subject say so
  for (t in c("t_lab_shift", "t_response")) {
    a <- if (t == "t_response") c("  population: SAF", "  param: BOR") else "  param: [ALT]"
    expect_match(pg_run(d, xo_lines(t, a, if (t == "t_response") "adrs_sub" else "rec_sub"), "XO")$stop,
                 xo_not[[t]], info = t)
  }
})

test_that("SR1502 SR1484: the differences from a control group are of each group's own subjects (t_event, f_rate_plot)", {
  skip_on_cran()
  for (p in c("haven", "ratesci")) skip_if_not_installed(p)
  d <- xo_study(withr::local_tempdir())
  # (B minus A by hand, Newcombe's interval: 2/3 - 2/4, 0/3 - 1/4)
  x <- pg_run(d, xo_lines("t_event", c(xo_reports$t_event$args[-2L], "  ref_group: Drug A"), "rec_sub"), "XO")
  expect_identical(pg_row(x, "Any"), c("2 (50.0)", "2 (66.7)", "16.7 (-41.1, 61.0)"))
  expect_identical(pg_row(x, "Serious"), c("1 (25.0)", "0", "-25.0 (-69.9, 34.8)"))
  # the figure's numbers, from its ARD: rows by a variable, and rows by conditions
  for (rows in list("  row_var: AEDECOD", xo_reports$t_event$args[-(1:2)])) {
    l <- sub("^kind: table", "kind: figure", xo_lines("f_rate_plot", c("  from: ADAE", "  population: SAF", rows, "  ref_group: Drug A"), "rec_sub"))
    f <- file.path(d, "spec", "outputs", "XO.yml")
    writeLines(c("id: XO", l[l != "content: []"]), f)
    a <- as.data.frame(suppressMessages(suppressWarnings(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "XO", save = FALSE))))
    n <- a[a$stat_name %in% "n" & a$analysis_id %in% c("RATE", "ANY", "SER") & !vapply(a$group1_level, is.null, NA), ]
    got <- tapply(unlist(n$stat), paste(unlist(n$group1_level), vapply(seq_len(nrow(n)), function(i)
      if (n$analysis_id[i] == "RATE") as.character(unlist(n$variable_level[i])) else n$analysis_id[i], "")), sum)
    want <- if (length(rows) == 1L) c("Drug A Headache" = 1, "Drug A Nausea" = 1, "Drug B Headache" = 1, "Drug B Nausea" = 1) else
      c("Drug A ANY" = 2, "Drug A SER" = 1, "Drug B ANY" = 2, "Drug B SER" = 0)
    expect_equal(c(got)[names(want)], want)
  }
})

test_that("SR1499 SR1502: t_summary on the subjects' treatments: each group's subjects, the Total each once", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  l <- function(...) c("spec_version: 3", "kind: table", "label: Crossover", "template:", "  name: tflspec_v1/t_summary",
                       "  by: [TRTA]", "  population: SAF", ..., "data:", "  - {id: adsl_sub, from: ADPER}", "content: []")
  x <- pg_run(d, l("  categorical: [SEX]", "  total: true"), "XO")
  expect_identical(pg_row(x, "F"), c("2 (50.0)", "2 (66.7)", "2 (50.0)"))
  expect_identical(pg_row(x, "M"), c("2 (50.0)", "1 (33.3)", "2 (50.0)"))
  expect_true(any(grepl("(N=4)", unlist(x$rows), fixed = TRUE)))
  y <- pg_run(d, l("  continuous: [AGE]", "  categorical: [SEX]"), "XO")
  expect_identical(pg_row(y, "n"), c("4", "3"))
})

test_that("SR1507: a Total over values stops when a subject has several treatments, the Check says it before", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  says <- "a Total column of values isn't possible here: 3 subjects have values under several groups of TRTA"
  l <- xo_lines("t_by_visit", c(xo_reports$t_by_visit$args, "  total: true"), "rec_sub")
  expect_match(pg_run(d, l, "XO")$stop, says, fixed = TRUE)
  writeLines(c("id: XO", l), file.path(d, "spec", "outputs", "XO.yml"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  expect_true(any(ck$level == "error" & grepl(says, ck$message, fixed = TRUE)))
  s <- pg_run(d, c("spec_version: 3", "kind: table", "label: Crossover", "template:", "  name: tflspec_v1/t_summary", "  by: [TRTA]",
                   "  population: SAF", "  continuous: [AGE]", "  total: true", "data:", "  - {id: adsl_sub, from: ADPER}", "content: []"), "XO")
  expect_match(s$stop, says, fixed = TRUE)
})

test_that("SR1499: one row a subject: the program has no step of a subject under several treatments", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "XO.yml")
  writeLines(c("id: XO", sub("ADPER", "ADSL", sub("TRTA\\]$", "TRT01A]", sub("^  - .*$", "  - {id: rec_sub, subjects_by: [STUDYID, USUBJID]}",
             xo_lines("t_event", xo_reports$t_event$args, "rec_sub"))))), f)
  p <- paste(suppressMessages(suppressWarnings(tfl_ard_code(tfl_read_study_spec(d), output_id = "XO", save = FALSE))), collapse = "\n")
  expect_no_match(p, "total_n_once|first_group|paste\\(USUBJID|distinct\\(")
})
