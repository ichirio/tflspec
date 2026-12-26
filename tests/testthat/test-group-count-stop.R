# Records kept by a group (a crossover: `subjects_by: [USUBJID, TRTA]`, a subject
# under several treatments): this version counts a Total once for each group
# of a subject and some analyses wrongly in the groups themselves, so what it
# cannot count stops, in the program, with a message.  What it counts right
# goes on (a small crossover study counted by hand, helper-crossover.R).

gc_lines <- function(template, args, row = "rec_sub", by = "TRTA", subject_from = "ADPER", subjects_by = c("USUBJID", "TRTA")) {
  c("spec_version: 3", "kind: table", "label: Crossover", "template:", paste0("  name: tflspec_v1/", template),
    paste0("  subject_from: ", subject_from), paste0("  by: [", by, "]"), args, "data:",
    sprintf("  - {id: %s, subjects_by: [%s]}", row, paste(subjects_by, collapse = ", ")), "content: []")
}

test_that("a Total over records kept by a group stops, and says to leave the Total out", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  x <- pg_run(d, gc_lines("t_hierarchy", c("  hierarchy: [AEDECOD]", "  total: true")), "XO")
  expect_match(x$stop, "the Total column cannot be made when a subject has its records kept by TRTA", fixed = TRUE)
  expect_match(x$stop, "Leave the Total out (`total: false`), or use a later version of tflspec.", fixed = TRUE)
  x <- pg_run(d, gc_lines("t_hierarchy", c("  hierarchy: [AEDECOD]", "  total: true"), subjects_by = c("USUBJID", "TRTA", "STUDYID")), "XO")
  expect_match(x$stop, "the Total column cannot be made", fixed = TRUE)
  x <- pg_run(d, gc_lines("t_shift", c("  from: ADLB", "  total: true")), "XO")
  expect_match(x$stop, "the Total column cannot be made", fixed = TRUE)
})

test_that("what the groups' columns count wrongly stops with or without a Total, and does not say to leave the Total out", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  for (total in list(character(), "  total: true")) {
    x <- pg_run(d, gc_lines("t_event", c("  from: ADAE", total, "  events:", "    - {id: ANY, label: Any}")), "XO")
    expect_match(x$stop, "this version cannot count this table when a subject has its records kept by TRTA", fixed = TRUE)
    expect_match(x$stop, "Use a later version of tflspec.", fixed = TRUE)
    expect_no_match(x$stop, "total: false", fixed = TRUE)
  }
  # (with the risk difference of a control group)
  x <- pg_run(d, gc_lines("t_event", c("  from: ADAE", "  events:", "    - {id: ANY, label: Any}", "  ref_group: Drug A")), "XO")
  expect_match(x$stop, "this version cannot count this table", fixed = TRUE)
  x <- pg_run(d, gc_lines("t_lab_shift_grade", c("  param: [ALT]", "  direction: high")), "XO")
  expect_match(x$stop, "this version cannot count this table", fixed = TRUE)
})

test_that("the rate plot counted by conditions stops, by a variable's values goes on", {
  skip_on_cran()
  for (p in c("haven", "ratesci")) skip_if_not_installed(p)
  d <- xo_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "XO.yml")
  build <- function(rows) {
    l <- sub("^kind: table", "kind: figure", gc_lines("f_rate_plot", c("  from: ADAE", "  population: SAF", rows, "  ref_group: Drug A")))
    writeLines(c("id: XO", l[l != "content: []"]), f)
    suppressMessages(suppressWarnings(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "XO", save = FALSE)))
  }
  expect_error(build(c("  events:", "    - {id: ANY, label: Any}")), "this version cannot count this table", fixed = TRUE)
  expect_s3_class(build("  row_var: AEDECOD"), "data.frame")
})

test_that("what is counted right goes on: no Total, or one group a subject, or no subjects_by", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- xo_study(withr::local_tempdir())
  # (a hierarchy without a Total: each group's own subjects, counted by hand)
  x <- pg_run(d, gc_lines("t_hierarchy", "  hierarchy: [AEDECOD]"), "XO")
  expect_null(x$stop)
  expect_identical(pg_row(x, "Headache"), c("1 (25.0)", "1 (33.3)"))
  expect_identical(pg_row(x, "Nausea"), c("1 (25.0)", "1 (33.3)"))
  # (the values' tables, and the shift of a test, without a Total)
  for (a in list(c("  from: ADLB", "  population: SAF", "  param: [ALT]"), c("  from: ADLB"))) {
    expect_null(pg_run(d, gc_lines(if ("  param: [ALT]" %in% a) "t_by_visit" else "t_shift", a), "XO")$stop)
  }
  # (subjects_by without a group among the columns of by: the Total is as it was)
  x <- pg_run(d, gc_lines("t_hierarchy", c("  hierarchy: [AEDECOD]", "  total: true"), by = "SEX", subject_from = "ADSL",
                          subjects_by = "USUBJID"), "XO")
  expect_null(x$stop)
  # (a group's one value a subject in the subjects' data: the Total each once)
  per <- haven::read_xpt(file.path(d, "adam", "adper.xpt"))
  haven::write_xpt(per[!duplicated(per$USUBJID), ], file.path(d, "adam", "adper.xpt"))
  x <- pg_run(d, gc_lines("t_hierarchy", c("  hierarchy: [AEDECOD]", "  total: true")), "XO")
  expect_null(x$stop)
  expect_true(any(grepl("Total (N=4)", gsub(" +", " ", unlist(x$rows)), fixed = TRUE)))
})
