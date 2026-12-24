# A pooled group (SR1446, SR1447): the report's `then:` on adsl_sub gives the subjects of two
# doses once more, as the group "Drug 10 + 20 mg".  A small study whose numbers
# are counted by hand (R/ard_own_groups.R).

pg_pool <- "Drug 10 + 20 mg"

# 4 subjects of Placebo, 3 of each dose; the adverse events:
#   Headache  P1 P1  A1 A2     B2
#   Nausea    P2     A1        B1 B1 B1
pg_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  id <- c(paste0("P", 1:4), paste0("A", 1:3), paste0("B", 1:3))
  arm <- rep(c("Placebo", "Drug 10 mg", "Drug 20 mg"), c(4, 3, 3))
  sl <- data.frame(STUDYID = "PG", USUBJID = id, SUBJID = id, TRT01A = arm, TRT01P = arm, SAFFL = "Y", FASFL = "Y",
                   AGE = c(40, 50, 60, 70, 30, 40, 50, 50, 60, 70), SEX = c("F", "M", "M", "M", "F", "F", "M", "F", "M", "M"))
  ev <- c("P1", "P1", "A1", "A2", "B2", "P2", "A1", "B1", "B1", "B1")
  ae <- data.frame(STUDYID = "PG", USUBJID = ev, AESEQ = seq_along(ev), TRTEMFL = "Y",
                   AEBODSYS = "BODY", AEDECOD = rep(c("Headache", "Nausea"), each = 5))
  tte <- data.frame(STUDYID = "PG", USUBJID = id, PARAMCD = "OS", PARAM = "Overall Survival",
                    AVAL = c(2, 4, 6, 8, 5, 9, 12, 7, 10, 14), AVALU = "MONTHS",
                    CNSR = c(0, 0, 0, 1, 0, 0, 1, 0, 1, 1))
  for (x in c("adsl", "adae", "adtte")) {
    haven::write_xpt(switch(x, adsl = sl, adae = ae, adtte = tte), file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "PG-1")
  copy_series_templates(d, paste0("tflspec_v1/", c("t_summary", "t_event", "t_hierarchy", "f_km")))
  d
}

pg_lines <- function(template, ..., by = "TRT01A", pool = TRUE, then = NULL, kind = "table") {
  arms <- c("Placebo", "Drug 10 mg", "Drug 20 mg", if (pool) pg_pool)
  then <- then %||% if (pool) sprintf(paste0(
    "(\\(d) dplyr::bind_rows(d, dplyr::mutate(dplyr::filter(d, %1$s != \"Placebo\"), %1$s = \"%2$s\")))() |> ",
    "dplyr::mutate(%1$s = factor(%1$s, levels = c(%3$s)))"), by, pg_pool, paste0("\"", arms, "\"", collapse = ", "))
  c("spec_version: 3", paste("kind:", kind), "label: Pooled", "template:", paste0("  name: tflspec_v1/", template),
    paste("  by:", by), ..., "codelists:", paste0("  ", by, ":"), sprintf("    - {value: %s}", arms),
    if (length(then)) c("data:", "  - id: adsl_sub", paste0("    then: !r '", then, "'")), "content: []")
}

# the RTF of a report: its rows' cells, or the message it stops with
pg_run <- function(d, lines, id = "PG-1") {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), lines), f)
  on.exit(unlink(f))
  p <- tryCatch(suppressWarnings(suppressMessages(tfl_run_output(f, dir = d))), error = function(e) conditionMessage(e))
  if (!file.exists(p)) return(list(stop = p))
  s <- paste(readLines(p, warn = FALSE), collapse = "\n")
  rows <- regmatches(s, gregexpr("\\\\trowd[\\s\\S]*?\\\\row\\b", s, perl = TRUE))[[1L]]
  cells <- lapply(rows, function(r) {
    x <- strsplit(r, "\\\\cell(?![a-z])", perl = TRUE)[[1L]]
    x <- gsub("\\\\u-?[0-9]+ ?\\??", " ", x)
    trimws(gsub("\\s+", " ", gsub("[{} ]", " ", gsub("\\\\'[0-9a-f]{2}|\\\\~|\\\\[a-z]+-?[0-9]* ?", " ", x))))
  })
  list(rows = cells, text = s)
}
# the value cells of the row whose first cell is `label`
pg_row <- function(x, label) {
  hit <- Filter(function(r) identical(r[1L], label), x$rows)
  if (length(hit)) gsub(" +", " ", hit[[1L]][-c(1L, length(hit[[1L]]))])
}

pg_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
}

test_that("SR1446 SR1447: a pooled group is a column of t_hierarchy, and the Total counts each subject once", {
  pg_skip()
  d <- pg_study(withr::local_tempdir("pooled"))
  x <- pg_run(d, pg_lines("t_hierarchy", "  total: true"))
  expect_null(x$stop, info = x$stop)
  expect_identical(pg_row(x, "Subjects with at least one event"),
                   c("2 (50.0)", "2 (66.7)", "2 (66.7)", "4 (66.7)", "6 (60.0)"))
  expect_identical(pg_row(x, "Headache"), c("1 (25.0)", "2 (66.7)", "1 (33.3)", "3 (50.0)", "4 (40.0)"))
  expect_identical(pg_row(x, "Nausea"), c("1 (25.0)", "1 (33.3)", "1 (33.3)", "2 (33.3)", "3 (30.0)"))
  for (n in c("(N=4)", "(N=3)", "(N=6)", "(N=10)")) expect_true(grepl(n, x$text, fixed = TRUE), info = n)
  expect_false(grepl("(N=16)", x$text, fixed = TRUE))
  # min_pct in the Total: Nausea, 30.0% of the 10 subjects, stays at 30
  y <- pg_run(d, pg_lines("t_hierarchy", "  total: true", "  min_pct: 30", "  min_pct_in: total"))
  expect_false(is.null(pg_row(y, "Nausea")))
})

test_that("SR1447: a pooled group in t_event: the Total's subjects and events once, on a page of page_by too", {
  pg_skip()
  d <- pg_study(withr::local_tempdir("pooled"))
  x <- pg_run(d, pg_lines("t_event", "  from: ADAE", "  total: true", "  event_count: true", "  events:",
                          "    - {id: ANY, label: Any TEAE}"))
  expect_null(x$stop, info = x$stop)
  expect_identical(pg_row(x, "Any TEAE"), c("2 (50.0)", "3", "2 (66.7)", "3", "2 (66.7)", "4", "4 (66.7)", "7", "6 (60.0)", "10"))
  # the page F: P1, A1, A2, B1, all with an event (2, 2, 1 and 3 events)
  y <- pg_run(d, pg_lines("t_event", "  from: ADAE", "  total: true", "  event_count: true", "  page_by: SEX", "  events:",
                          "    - {id: ANY, label: Any TEAE}"))
  expect_null(y$stop, info = y$stop)
  expect_identical(pg_row(y, "Any TEAE"), c("1 (100)", "2", "2 (100)", "3", "1 (100)", "3", "3 (100)", "6", "4 (100)", "8"))
})

test_that("SR1446 SR1447: a pooled group in t_summary: the Total is of each subject once", {
  pg_skip()
  d <- pg_study(withr::local_tempdir("pooled"))
  x <- pg_run(d, pg_lines("t_summary", "  population: SAF", "  continuous: [AGE]", "  total: true",
                          "  cells: {n: \"{N}\", Mean: \"{mean}\"}"))
  expect_null(x$stop, info = x$stop)
  expect_identical(pg_row(x, "n"), c("4", "3", "3", "6", "10"))
  expect_identical(as.numeric(pg_row(x, "Mean")), c(55, 40, 60, 50, 52))
  expect_true(grepl("(N=10)", x$text, fixed = TRUE))
})

test_that("SR1447: the order by the total: the Total column's, else the table stops and names sort_column", {
  pg_skip()
  d <- pg_study(withr::local_tempdir("pooled"))
  x <- pg_run(d, pg_lines("t_hierarchy"))
  expect_match(x$stop, "sort_column", fixed = TRUE)
  x <- pg_run(d, pg_lines("t_hierarchy", "  sort_column: Placebo"))
  expect_null(x$stop, info = x$stop)
})

test_that("SR1446: a subject twice in the same group stops, in a table of the subjects too", {
  pg_skip()
  d <- pg_study(withr::local_tempdir("pooled"))
  twice <- "(\\(d) dplyr::bind_rows(d, utils::head(d, 1)))()"
  for (tp in c("t_summary", "t_hierarchy")) {
    x <- pg_run(d, pg_lines(tp, if (tp == "t_summary") c("  population: SAF", "  continuous: [AGE]"), pool = FALSE, then = twice))
    expect_match(x$stop, "1 subject(s) twice in the same group", fixed = TRUE, info = tp)
  }
})

test_that("SR1446: one record a subject, the group forgotten, stops: the pooled group would count 0", {
  pg_skip()
  d <- pg_study(withr::local_tempdir("pooled"))
  l <- pg_lines("t_hierarchy", "  total: true")
  own <- function(x) append(l, c("  - id: rec_sub", paste0("    then: !r dplyr::distinct(", x, ", .keep_all = TRUE)")), length(l) - 1L)
  expect_match(pg_run(d, own("USUBJID, AEDECOD"))$stop, "names the group too", fixed = TRUE)
  expect_null(pg_run(d, own("USUBJID, TRT01A, AEDECOD"))$stop)
})

test_that("SR1447: f_km: a log-rank test of groups that share subjects stops and names ref_group; the hazard ratios do not", {
  pg_skip()
  d <- pg_study(withr::local_tempdir("pooled"))
  km <- function(stats) pg_lines("f_km", "  param: OS", "  population: SAF", "  ref_group: Placebo",
                                 paste0("  summary_stats: [", stats, "]"), by = "TRT01P", kind = "figure")
  x <- pg_run(d, km("n, hr, pvalue"))
  expect_match(x$stop, "p-value", fixed = TRUE)
  expect_match(x$stop, "ref_group", fixed = TRUE)
  expect_null(pg_run(d, km("n, hr"))$stop)
})

test_that("SR1446: no pooled group: a report's own then leaves the table as it is", {
  pg_skip()
  d <- pg_study(withr::local_tempdir("pooled"))
  same <- function(x) gsub("[0-9]{2}[A-Za-z]{3}20[0-9]{2} +[0-9:]+", "T", x$text)
  a <- pg_run(d, pg_lines("t_hierarchy", "  total: true", pool = FALSE))
  b <- pg_run(d, pg_lines("t_hierarchy", "  total: true", pool = FALSE, then = "dplyr::mutate(X = 1)"))
  expect_null(a$stop)
  expect_identical(same(a), same(b))
})
