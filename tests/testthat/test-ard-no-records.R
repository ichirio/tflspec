# The ARD of no records (spec 7-1-8 SR1272, 7-1-8-1 SR1273, 7-1-8-2 SR1274)
# and the subjects with a record, ANY_RECORD (7-1-8-3 SR1275), which no table
# prints (3-1-13-4 SR1280); a table with records keeps its rows, its counts
# 0 or not (3-1-13-3 SR1279); the plan_empty card's when: true, false or !r (SR1301).
# The package's sample data (fictional) only.

anr_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# A study of the sample data (ADSL, ADAE, ADLB)
anr_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "XYZ-001"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

# The report (`tpl`: the lines under template:) written and its ARD built
anr_ard <- function(d, id, tpl, more = NULL) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: Subjects", more, "template:", tpl), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  as.data.frame(suppressWarnings(suppressMessages(
    tfl_build_ard(st, dir = d, output_id = id, save = FALSE))))
}

# the study helpers (records_none(), bign_drop()) as a program has them
anr_helpers <- function() {
  env <- new.env()
  eval(parse(text = tfl_helpers_code()), env)
  env
}

# an analysis's statistic, a value a group
anr_stat <- function(a, id, stat) {
  as.numeric(unlist(a$stat[a$analysis_id %in% id & a$stat_name %in% stat]))
}

anr_none <- '  where: !r USUBJID == "NO-SUCH-ID"'
anr_tpls <- list(
  t_summary = c("  name: tflspec_v1/t_summary", "  population: SAF", "  by: [TRT01A]",
                "  continuous: [AGE]", "  categorical: [RACE]"),
  t_event = c("  name: tflspec_v1/t_event", "  by: [TRT01A]", "  from: ADAE",
              "  events:", "    - {id: ANYAE, label: Any TEAE, where: !r TRTEMFL == \"Y\"}"),
  t_hierarchy = c("  name: tflspec_v1/t_hierarchy", "  population: SAF", "  by: [TRT01A]",
                  "  from: ADAE"),
  t_shift = c("  name: tflspec_v1/t_shift", "  population: SAF", "  by: [TRT01A]", "  from: ADLB",
              "  baseline: BNRIND", "  post: ANRIND"),
  t_by_visit = c("  name: tflspec_v1/t_by_visit", "  population: SAF", "  by: [TRT01A]",
                 "  from: ADLB", "  param: [ALT]"))

test_that("SR1272/SR1275/SR1278: with no record each table template's ARD is made, and records_none() says so", {
  anr_skip()
  d <- anr_study(file.path(tempfile("anr-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  h <- anr_helpers()
  for (nm in names(anr_tpls)) {
    tpl <- anr_tpls[[nm]]
    tpl <- c(tpl, anr_none)
    a <- anr_ard(d, toupper(nm), tpl)
    expect_true(h$records_none(a), info = nm)
    # (and after bign_drop(), which keeps the rows aside)
    expect_true(h$records_none(h$bign_drop(a)), info = nm)
    if (nm == "t_hierarchy") {
      # (its first row is the count: no ANY_RECORD)
      expect_false("ANY_RECORD" %in% a$analysis_id, info = nm)
      next
    }
    if (nm == "t_summary") {
      # (its analyses read BIGN's subjects, the where on them: BIGN's N is the count)
      expect_false("ANY_RECORD" %in% a$analysis_id, info = nm)
      expect_true(all(anr_stat(a, "BIGN", "n") == 0), info = nm)
      next
    }
    n <- anr_stat(a, "ANY_RECORD", "n")
    expect_true(length(n) >= 2L && all(n == 0), info = nm)
    expect_true(all(anr_stat(a, "ANY_RECORD", "N") > 0), info = nm)
  }
})

test_that("SR1275: a header N of all the set's subjects and a where on the report's subjects: ANY_RECORD", {
  anr_skip()
  d <- anr_study(file.path(tempfile("anr-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  h <- anr_helpers()
  more <- c("data:", "  - id: adsl_all", "    from: ADSL", "    population: SAF")
  a <- anr_ard(d, "T-SA", c(anr_tpls$t_summary, "  col_header_n_data: adsl_all", anr_none), more)
  expect_true(all(anr_stat(a, "BIGN", "n") > 0))
  expect_true(all(anr_stat(a, "ANY_RECORD", "n") == 0))
  expect_true(h$records_none(a))
})

test_that("SR1275/SR1280: a table without BIGN has ANY_RECORD too, and does not print it", {
  anr_skip()
  d <- anr_study(file.path(tempfile("anr-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  o <- tfl_set_report_set(spec_output("table", "T-NB", label = "AE severity",
    ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF"),
                                    list(id = "adae_sub", from = "ADAE", subjects_in = "adsl_sub")),
               analyses = list(list(id = "SEV", method = "categorical", data = "adae_sub",
                                    by = "TRT01A", variables = "AESEV"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-NB.yml"))
  st <- tfl_read_study_spec(d)
  a <- as.data.frame(suppressWarnings(suppressMessages(
    tfl_build_ard(st, dir = d, output_id = "T-NB", save = FALSE))))
  expect_false("BIGN" %in% a$analysis_id)
  expect_true(all(anr_stat(a, "ANY_RECORD", "n") > 0))
  expect_false(anr_helpers()$records_none(a))
  rtf <- readLines(suppressWarnings(suppressMessages(tfl_run_output("T-NB", dir = d))), warn = FALSE)
  txt <- paste(rtf, collapse = "\n")
  expect_false(grepl("Subjects with a record", txt, fixed = TRUE))
  expect_false(grepl("ANY_RECORD", txt, fixed = TRUE))
})

test_that("SR1273/SR1274: rows known before the records keep their 0 rows; rows from the records' values have none", {
  anr_skip()
  d <- anr_study(file.path(tempfile("anr-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  # RACE has no code list: no row; AGE (continuous): N 0, the mean missing
  a <- anr_ard(d, "T-S", c(anr_tpls$t_summary, anr_none))
  expect_identical(unique(anr_stat(a, "AGE", "N")), 0)
  expect_true(all(is.na(anr_stat(a, "AGE", "mean"))))
  expect_false("RACE" %in% a$analysis_id)
  # t_event: its condition's row, n 0 with the population's N
  a <- anr_ard(d, "T-E", c(anr_tpls$t_event, anr_none))
  expect_true(all(anr_stat(a, "ANYAE", "n") == 0))
  expect_true(all(anr_stat(a, "ANYAE", "N") > 0))
})

test_that("SR1275/SR1279/SR1280: records whose counts are all 0 -- ANY_RECORD n > 0, the table's rows shown, ANY_RECORD not printed", {
  anr_skip()
  d <- anr_study(file.path(tempfile("anr-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  tpl <- c("  name: tflspec_v1/t_event", "  by: [TRT01A]", "  from: ADAE",
           "  events:", "    - {id: NONE, label: No such event, where: !r AEDECOD == \"NO SUCH TERM\"}")
  a <- anr_ard(d, "T-Z", tpl)
  expect_true(all(anr_stat(a, "NONE", "n") == 0))
  expect_true(all(anr_stat(a, "ANY_RECORD", "n") > 0))
  rtf <- readLines(suppressWarnings(suppressMessages(tfl_run_output("T-Z", dir = d))), warn = FALSE)
  txt <- paste(rtf, collapse = "\n")
  expect_true(grepl("No such event", txt, fixed = TRUE))
  expect_false(grepl("Subjects with a record", txt, fixed = TRUE))
  expect_false(grepl("ANY_RECORD", txt, fixed = TRUE))
})

test_that("SR1301: the plan_empty card's when takes the four names, true, false or !r; any other value is an error", {
  ok <- function(w) nrow(tfl_schema_check(tfl_item("plan_empty", list(text = "None.", when = w)))) == 0L
  expect_true(ok("all_zero"))
  expect_true(ok(TRUE))
  expect_true(ok(FALSE))
  expect_true(ok(tfl_r("records_none(ard)")))
  expect_false(ok("never"))
  code <- function(w) paste(tfl_content_code(spec_output("table", "T-1", content = list(
    tfl_item("table_plan", list(cols = "ARM")),
    tfl_item("plan_empty", list(text = "None.", when = w)))), pipe = "|>"), collapse = "\n")
  expect_match(code(FALSE), "plan_empty(text = \"None.\", when = FALSE)", fixed = TRUE)
  expect_match(code(tfl_r("nrow(ard) == 0")), "plan_empty(text = \"None.\", when = nrow(ard) == 0)",
               fixed = TRUE)
})

# A study whose ADSL has a numeric column with no value (XNA: its summary
# N 0 everywhere), and a report of it
# with no BIGN: one analysis on the set's whole subjects (`where`: the
# set's subjects kept, none when it selects no one)
anr_whole <- function(d, id, where = NULL, cols = "TRT01A") {
  sl <- tflspec:::.ai_chr(tflspec::adsl)
  sl$XNA <- NA_real_
  haven::write_xpt(sl, file.path(d, "adam", "adsl.xpt"))
  o <- tfl_set_report_set(spec_output("table", id, label = "No value",
    ard = list(analysis_data = list(c(list(id = "adsl_sub", from = "ADSL", population = "SAF"),
                                      if (!is.null(where)) list(where = where))),
               analyses = list(c(list(id = "XNA", method = "continuous", data = "adsl_sub",
                                      variables = "XNA"), if (length(cols)) list(by = cols)))),
    content = list(tfl_item("table_plan", c(if (length(cols)) list(cols = cols), list(rows = "variable"))),
                   tfl_item("plan_cells", list(continuous = "{N}")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", paste0(id, ".yml")))
  st <- tfl_read_study_spec(d)
  as.data.frame(suppressWarnings(suppressMessages(
    tfl_build_ard(st, dir = d, output_id = id, save = FALSE))))
}

test_that("SR1275/SR1278/SR1279: the set's whole subjects, no BIGN, a variable with no value: ANY_RECORD, a table", {
  anr_skip()
  d <- anr_study(file.path(tempfile("anr-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  h <- anr_helpers()
  # subjects: n > 0, not empty, the table made
  a <- anr_whole(d, "T-W")
  expect_true(all(anr_stat(a, "ANY_RECORD", "n") > 0))
  expect_false(h$records_none(a))
  expect_true(file.exists(suppressWarnings(suppressMessages(tfl_run_output("T-W", dir = d)))))
  # no subject: n 0, empty
  a <- anr_whole(d, "T-W0", where = tfl_r('USUBJID == "NO-SUCH-ID"'))
  expect_true(all(anr_stat(a, "ANY_RECORD", "n") == 0))
  expect_true(h$records_none(a))
})

test_that("SR1275: a table with no group: one ANY_RECORD row", {
  anr_skip()
  d <- anr_study(file.path(tempfile("anr-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  h <- anr_helpers()
  a <- anr_whole(d, "T-G", cols = NULL)
  expect_length(anr_stat(a, "ANY_RECORD", "n"), 1L)
  expect_false(h$records_none(a))
  a <- anr_whole(d, "T-G0", where = tfl_r('USUBJID == "NO-SUCH-ID"'), cols = NULL)
  expect_identical(anr_stat(a, "ANY_RECORD", "n"), 0)
  expect_true(h$records_none(a))
})

test_that("SR1358/SR1281/SR1359/SR1360: t_shift, t_by_visit, t_listing_summary and t_pk_conc with no record print empty_text alone", {
  anr_skip()
  d <- anr_study(file.path(tempfile("anr-"), "study"))
  on.exit(unlink(dirname(d), recursive = TRUE))
  tpls <- list(
    T_SH = anr_tpls$t_shift,
    T_BV = anr_tpls$t_by_visit,
    T_LS = c("  name: tflspec_v1/t_listing_summary", "  population: SAF", "  from: ADLB",
             "  by: [TRT01A]", "  across: PARAMCD"),
    T_PK = c("  name: tflspec_v1/t_pk_conc", "  population: SAF", "  from: ADLB",
             "  by: [TRT01A]", "  across: AVISIT"))
  for (id in names(tpls)) {
    f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
    writeLines(c(paste0("id: ", id), "kind: table", "label: Subjects", "template:",
                 tpls[[id]], anr_none), f)
    st <- tfl_read_study_spec(d)
    tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
    txt <- paste(readLines(suppressWarnings(suppressMessages(tfl_run_output(id, dir = d))),
                           warn = FALSE), collapse = "\n")
    expect_true(grepl("No observations meet the reporting criteria.", txt, fixed = TRUE), info = id)
    # the sentence alone: no page heading, no column header
    expect_false(grepl("Parameter:", txt, fixed = TRUE), info = id)
    expect_false(grepl("Summary Statistics", txt, fixed = TRUE), info = id)
  }
})
