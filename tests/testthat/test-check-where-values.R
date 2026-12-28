# SR1497: tfl_check_spec(adam = ) warns of a condition whose text values the
# data and the variable's code list do not have.  Fictional data only: the
# package's sample ADSL and ADAE (AEREL is RELATED or NOT RELATED, AESER N or Y).

wv_study <- function(d, flag_default = FALSE, recode = NULL) {
  tplfig_study(d, c("adsl", "adae"), "WV-1", recode = recode)
  if (flag_default) {
    f <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_event.yml")
    y <- readLines(f)
    at <- grep("^  where:", y)[1L]
    writeLines(append(y, "    default: !r AEREL == \"POSSIBLE\"", after = at), f)
  }
  d
}

# One t_event report; `where` its data row's condition (NULL: not written),
# `events` the lines of its events
wv_report <- function(d, id = "T-1", where = NULL, events = NULL, extra = NULL) {
  events <- events %||% c("    - {id: ANY, label: Any TEAE}",
                          "    - {id: REL, label: Related, where: !r AEREL == \"POSSIBLE\"}")
  writeLines(c("spec_version: 3", paste("id:", id), "kind: table", "label: Events", "template:",
               "  name: tflspec_v1/t_event", "  population: SAF", "  from: ADAE", "  subject_from: ADSL",
               "  by: TRT01A",
               if (length(where)) paste0("  where: !r ", where),
               "  events:", events, extra),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  invisible(d)
}

wv_rows <- function(d, adam = TRUE) {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  r <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = adam)))
  r[grepl("^T-", r$output_id) & grepl("the data and the code list", r$message, fixed = TRUE), , drop = FALSE]
}

wv_findings <- function(d, data = TRUE) {
  r <- suppressMessages(suppressWarnings(tfl_check_findings(d, data = data)))
  r[grepl("the data and the code list", r$message, fixed = TRUE), , drop = FALSE]
}

wv_skip <- function() {
  skip_on_cran()
  for (p in c("haven", "cards")) skip_if_not_installed(p)
}

test_that("SR1497, SR1506 a report's own event condition with a value the data lacks is one warning with its fields", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  wv_report(d)
  r <- wv_rows(d)
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "warning")
  expect_match(r$message, "^T-1: `AEREL == \"POSSIBLE\"`: the data and the code list of AEREL have no \"POSSIBLE\"")
  expect_match(r$message, "The values there are \"NOT RELATED\", \"RELATED\"", fixed = TRUE)
  expect_match(r$message, "Change it with `where` in the report.", fixed = TRUE)
  f <- wv_findings(d)
  expect_identical(nrow(f), 1L)
  expect_identical(f$output_id, "T-1")
  expect_identical(f$level, "check")
  expect_identical(f$rule, "K36")
  # the step, the row's id, the key, then the values: the variable, the unknown ones, the ones there are
  expect_identical(f$sheet, "analyses")
  expect_identical(f$row, "EVT")
  expect_identical(f$field, "events")
  a <- f$args[[1L]]
  expect_identical(a[1:3], c("AEREL == \"POSSIBLE\"", "AEREL", "\"POSSIBLE\""))
  expect_match(a[4L], "NOT RELATED", fixed = TRUE)
  # the sentence is the template with the values put in
  expect_identical(f$message, do.call(sprintf, c(list(f$template), as.list(a))))
  # asked for one report alone
  d2 <- wv_study(withr::local_tempdir())
  wv_report(d2, "T-1")
  wv_report(d2, "T-2")
  one <- suppressMessages(suppressWarnings(tfl_check_findings(d2, output_id = "T-2", data = TRUE)))
  one <- one[grepl("the data and the code list", one$message, fixed = TRUE), ]
  expect_identical(one$output_id, "T-2")
  # the check that reads no data does not make it
  expect_identical(nrow(wv_rows(d, adam = FALSE)), 0L)
  expect_identical(nrow(wv_findings(d, data = FALSE)), 0L)
})

test_that("SR1497, SR1506 a data row's own condition is found in the data step, key where", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  wv_report(d, where = "TRTEMFL == \"Y\" & AEREL != \"POSSIBLE\"", events = "    - {id: ANY, label: Any TEAE}")
  f <- wv_findings(d)
  expect_identical(nrow(f), 1L)
  expect_identical(f$sheet, "analysis_data")
  expect_identical(f$row, "rec_sub")
  expect_identical(f$field, "where")
  expect_identical(f$args[[1L]][1:2], c("AEREL != \"POSSIBLE\"", "AEREL"))
})

test_that("SR1497, SR1506 a template's default condition is said too, with its key", {
  wv_skip()
  d <- wv_study(withr::local_tempdir(), flag_default = TRUE)
  wv_report(d, events = "    - {id: ANY, label: Any TEAE}")
  f <- wv_findings(d)
  expect_identical(nrow(f), 1L)
  expect_identical(f$sheet, "analysis_data")
  expect_identical(f$field, "where")
  expect_identical(f$args[[1L]][2:3], c("AEREL", "\"POSSIBLE\""))
  expect_match(f$message, "T-1|the data and the code list of AEREL", fixed = FALSE)
})

test_that("SR1497, SR1506 several values: a warning only when none is known; a negation counts like the form", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  ev <- function(w) c("    - {id: ANY, label: Any TEAE}", sprintf("    - {id: REL, label: Related, where: !r '%s'}", w))
  wv_report(d, events = ev("AEREL %in% c(\"Y\", \"RELATED\")"))
  expect_identical(nrow(wv_rows(d)), 0L)
  wv_report(d, events = ev("AEREL %in% c(\"Y\", \"POSSIBLE\", \"PROBABLE\")"))
  r <- wv_rows(d)
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "have no \"Y\", \"POSSIBLE\", \"PROBABLE\"", fixed = TRUE)
  wv_report(d, events = ev("!AEREL %in% c(\"POSSIBLE\")"))
  expect_identical(nrow(wv_rows(d)), 1L)
  wv_report(d, events = ev("AEREL != \"RELATED\""))
  expect_identical(nrow(wv_rows(d)), 0L)
})

test_that("SR1497, SR1506 the values there are are capped, the rest counted", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  wv_report(d, events = c("    - {id: ANY, label: Any TEAE}",
                          "    - {id: TERM, label: One term, where: !r AEDECOD == \"X\"}"))
  f <- wv_findings(d)
  expect_identical(nrow(f), 1L)
  expect_match(f$message, "The values there are (\"[^\"]+\", ){4}\"[^\"]+\" and others[.]")
  expect_identical(lengths(regmatches(f$args[[1L]][4L], gregexpr("\"", f$args[[1L]][4L]))) / 2L, 5)
})

test_that("SR1497, SR1506 no warning: a value the data has, a value the report's or the study's code list has", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  # the report's list names it
  wv_report(d, extra = c("codelists:", "  AEREL:", "    - {value: RELATED}", "    - {value: POSSIBLE}"))
  expect_identical(nrow(wv_rows(d)), 0L)
  # the study's list names it (no list of the report's)
  wv_report(d)
  writeLines(c("codelists:", "  AEREL:", "    - {value: NOT RELATED}", "    - {value: POSSIBLE}"),
             file.path(d, "spec", "defaults.yml"))
  expect_identical(nrow(wv_rows(d)), 0L)
  # the report's list leads: it does not name it, the study's does
  wv_report(d, extra = c("codelists:", "  AEREL:", "    - {value: RELATED}"))
  expect_identical(nrow(wv_rows(d)), 1L)
})

test_that("SR1497, SR1506 no warning for Y when the data has only N and blanks", {
  wv_skip()
  d <- wv_study(withr::local_tempdir(), recode = function(x, ds) {
    if (x == "adae") ds$AESER <- ifelse(is.na(ds$AESER), NA, "N")
    ds
  })
  wv_report(d, events = c("    - {id: ANY, label: Any TEAE}",
                          "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}"))
  expect_identical(nrow(wv_rows(d)), 0L)
  # another value the data lacks is still said
  wv_report(d, events = c("    - {id: ANY, label: Any TEAE}",
                          "    - {id: SER, label: Serious, where: !r AESER == \"YES\"}"))
  expect_identical(nrow(wv_rows(d)), 1L)
})

test_that("SR1497, SR1506 no warning: other forms, a column the dataset lacks, a number", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  ev <- function(...) c("    - {id: ANY, label: Any TEAE}",
                        unlist(Map(function(i, w) sprintf("    - {id: E%d, label: e, where: !r '%s'}", i, w),
                                   seq_along(c(...)), c(...))))
  # a function call, two variables, a number, a column the dataset has not, a value that is no text
  wv_report(d, events = ev("toupper(AEREL) == \"POSSIBLE\"", "AEREL == AEDECOD", "AETOXGR == 9",
                           "as.numeric(AETOXGR) >= 9", "NOSUCHVAR == \"A\"", "AEREL == paste0(\"POS\", \"SIBLE\")"))
  expect_identical(nrow(wv_rows(d)), 0L)
  # AEREL is a column of ADAE, not of the subjects' data: nothing is said of it there
  wv_report(d, events = c("    - {id: ANY, label: Any TEAE}",
    "    - {id: SUBJ, label: Subjects, where: !r AEREL == \"POSSIBLE\", data: adsl_sub}"))
  expect_identical(nrow(wv_rows(d)), 0L)
})

test_that("SR1497, SR1506 a condition on the subjects is read against the subjects' data", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  wv_report(d, events = c("    - {id: ANY, label: Any TEAE}",
    "    - {id: SUBJ, label: Subjects, where: !r SAFFL == \"POSSIBLE\", data: adsl_sub}"))
  r <- wv_rows(d)
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "`SAFFL == \"POSSIBLE\"`: the data and the code list of SAFFL have no \"POSSIBLE\"", fixed = TRUE)
})

test_that("SR1497, SR1506 no warning for a variable a step of the report makes or brings", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  wv_report(d, where = "AEREL2 == \"POSSIBLE\"", events = "    - {id: ANY, label: Any TEAE}",
            extra = c("data:", "  - {id: rec_sub, derive: \"AEREL2 = AEREL\"}"))
  expect_identical(nrow(wv_rows(d)), 0L)
})

test_that("SR1497, SR1506 each variable's values are read once a check, whatever the number of reports", {
  wv_skip()
  d <- wv_study(withr::local_tempdir())
  for (i in 1:4) wv_report(d, paste0("T-", i))
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  calls <- character()
  get_df <- function(dataset) {
    calls <<- c(calls, toupper(dataset))
    if (toupper(dataset) == "ADAE") tflspec::adae else tflspec::adsl
  }
  r <- suppressMessages(suppressWarnings(tflspec:::.check_where_values_rows(st, TRUE, names(outs), outs, get_df = get_df)))
  expect_identical(nrow(r), 4L)
  expect_identical(sum(calls == "ADAE"), 1L)
})
