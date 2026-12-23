# SR1393 (K32), SR1394 (K33), SR1395 (K34): tfl_check_spec() on a template
# report's own data rows: a row nothing reads, analyses of one template that read
# different records, an analysis that reads a row nobody has.  The cases are
# the study's f_km and t_summary on the package's sample data; static (no data read).

dr_study <- function() {
  d <- file.path(tempdir(), "dr-1")
  unlink(d, recursive = TRUE)
  invisible(tplfig_study(d, c("adsl", "adae", "adtte", "adlb"), id = "DR-1", series = "tflspec_v1"))
  td <- file.path(d, "spec", "series", "tflspec_v1", "templates")
  # (f_km and sample_dm_fn without their data rows: templates that read rows the report must give)
  without_rows <- function(from, to) {
    x <- readLines(file.path(td, paste0(from, ".yml")))
    a <- grep("^data:", x)
    z <- grep("^analysis:", x)
    x <- c(x[seq_len(a - 1L)], x[z:length(x)])
    x[grep("^name:", x)] <- paste0("name: ", to)
    writeLines(x, file.path(td, paste0(to, ".yml")))
  }
  without_rows("f_km", "km_norows")
  without_rows("sample_dm_fn", "no_rows")
  d
}

dr_rows <- function(d, lines) {
  f <- file.path(d, "spec", "outputs", "X-1.yml")
  writeLines(c("id: X-1", "label: A report", lines), f)
  on.exit(unlink(f))
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  r <- suppressMessages(suppressWarnings(tfl_check_spec(tfl_read_study_spec(d), output_id = "X-1", adam = FALSE)))
  r[r$level %in% c("warning", "error") & !grepl("COMPANY", r$item, fixed = TRUE), c("level", "item", "message"), drop = FALSE]
}

dr_km <- function(...) c("kind: figure", "template:", "  name: tflspec_v1/f_km", "  population: SAF", "  param: OS",
                         "  by: TRT01A", "  summary_stats: [n, events, hr, hr_ci]", "  ref_group: Control", ...)
# (the figure without its summary: the one analysis km_fit)
dr_km0 <- function(...) c("kind: figure", "template:", "  name: tflspec_v1/f_km", "  population: SAF", "  param: OS", "  by: TRT01A", ...)
dr_row <- c("data:", "  - id: adtte2_sub", "    from: ADTTE", "    subjects_in: adsl_sub", "    add: [TRT01A]",
            "    where: !r PARAMCD == 'OS' & AGEGR1 == '<65'")
# (the rows of one check: K32 "that the report adds", K33 "only some of", K35 "has no such step")
dr_only <- function(r, what) r[grepl(what, r$message, fixed = TRUE), , drop = FALSE]
dr_an <- function(...) c("analysis:", sprintf("  - {id: %s, data: adtte2_sub}", c(...)))

test_that("SR1393, K32: a data row the report adds that no analysis, row or code reads is a warning", {
  skip_on_cran()
  d <- dr_study()
  on.exit(unlink(d, recursive = TRUE))
  r <- dr_rows(d, c(dr_km(), dr_row))
  expect_identical(r$level, "warning")
  expect_match(r$message, "the data row `adtte2_sub` that the report adds is read by no analysis", fixed = TRUE)
  expect_match(r$message, "`data: adtte2_sub` in the analysis", fixed = TRUE)
  expect_match(r$message, "argument `where`", fixed = TRUE)
  # the template alone, an analysis that reads it, the argument `where`, a row of the template's id
  expect_identical(nrow(dr_rows(d, dr_km())), 0L)
  expect_identical(nrow(dr_only(dr_rows(d, c(dr_km0(), dr_row, dr_an("km_fit"))), "that the report adds")), 0L)
  expect_identical(nrow(dr_rows(d, dr_km("  where: !r AGEGR1 == '<65'"))), 0L)
  expect_identical(nrow(dr_rows(d, c(dr_km(), "data:", "  - {id: adtte_sub, from: ADTTE, subjects_in: adsl_sub, add: [TRT01A], where: !r PARAMCD == 'OS'}"))), 0L)
  # another row reads it (`from`), and code names it (`then`)
  expect_identical(nrow(dr_only(dr_rows(d, c(dr_km0(), "data:", "  - {id: adtte2_sub, from: ADTTE, subjects_in: adsl_sub}",
                                             "  - {id: adtte3_sub, from: adtte2_sub}", "analysis:", "  - {id: km_fit, data: adtte3_sub}")),
                                "that the report adds")), 0L)
  r <- dr_rows(d, c(dr_km0(), dr_row, "    then: !r dplyr::mutate(X = 1)", "  - {id: adtte3_sub, from: adtte2_sub, subjects_in: adsl_sub}",
                    "analysis:", "  - {id: km_fit, data: adtte3_sub}"))
  expect_identical(nrow(dr_only(r, "that the report adds")), 0L)
})

test_that("SR1393, K32: a figure defined by its own cards, its template a style: its record row is no addition", {
  skip_on_cran()
  d <- dr_study()
  on.exit(unlink(d, recursive = TRUE))
  r <- dr_rows(d, c("kind: figure", "template: {name: tflspec_v1/style_figure}", "data:",
                    "  - {id: adsl_sub, from: ADSL, population: SAF}",
                    "  - {id: adtte_sub, from: ADTTE, subjects_in: adsl_sub, add: [TRT01A], where: !r PARAMCD == 'OS'}",
                    "content:", "  - km_curves: {by: TRT01A, time: AVAL, censor: CNSR}"))
  expect_identical(nrow(dr_only(r, "that the report adds")), 0L)
})

test_that("SR1394, K33: only some of the template's analyses on another row: the records differ", {
  skip_on_cran()
  d <- dr_study()
  on.exit(unlink(d, recursive = TRUE))
  r <- dr_only(dr_rows(d, c(dr_km(), dr_row, dr_an("km_fit"))), "only some of")
  expect_identical(r$level, "warning")
  expect_match(r$message, "only some of tflspec_v1/f_km's analyses another `data:`", fixed = TRUE)
  expect_match(r$message, "km_fit reads `adtte2_sub`", fixed = TRUE)
  expect_match(r$message, "KM, EVENTS read `adtte_sub`", fixed = TRUE)
  # all but the one made from adtte_sub: still two kinds of records
  r <- dr_only(dr_rows(d, c(dr_km(), dr_row, dr_an("km_fit", "KM", "EVENTS"))), "only some of")
  expect_match(r$message, "COX reads `adtte_cmp`", fixed = TRUE)
  # every analysis moved; the template alone (its adtte_cmp is made from adtte_sub); a row from adtte_sub that only adds a step
  expect_identical(nrow(dr_only(dr_rows(d, c(dr_km(), dr_row, dr_an("km_fit", "KM", "EVENTS", "COX"))), "only some of")), 0L)
  expect_identical(nrow(dr_rows(d, dr_km())), 0L)
  expect_identical(nrow(dr_rows(d, c(dr_km(), "data:", "  - {id: adtte2_sub, from: adtte_sub, then: !r dplyr::mutate(X = 1)}",
                                     dr_an("km_fit")))), 0L)
  # (K35 is a check of its own: the row's own steps are the K35 test's)
  # without the summary there is the one analysis; a table's analysis of the report's own on a second row
  expect_identical(nrow(dr_only(dr_rows(d, c("kind: figure", "template:", "  name: tflspec_v1/f_km", "  population: SAF", "  param: OS",
                                             "  by: TRT01A", dr_row, dr_an("km_fit"))), "only some of")), 0L)
  expect_identical(nrow(dr_rows(d, c("kind: table", "template:", "  name: tflspec_v1/t_summary", "  population: SAF",
                                     "  by: TRT01A", "  continuous: [AVAL]", "data:",
                                     "  - {id: adlb_sub, from: ADLB, subjects_in: adsl_sub, add: [TRT01A], where: !r PARAMCD == 'ALT'}",
                                     "analysis:", "  - {id: CONT, data: adlb_sub}"))), 0L)
})

test_that("SR1395, K34: an analysis that reads a row neither the template nor the report has is an error that says what to add", {
  skip_on_cran()
  d <- dr_study()
  on.exit(unlink(d, recursive = TRUE))
  for (rows in list(NULL, c("data:", "  - {id: adsl_sub, from: ADSL, population: SAF}"))) {
    r <- dr_rows(d, c("kind: figure", "template:", "  name: tflspec_v1/km_norows", "  population: SAF", "  param: OS", "  by: TRT01A", rows))
    r <- r[grepl("adtte_sub", r$message, fixed = TRUE), , drop = FALSE]
    expect_identical(r$level, "error")
    expect_match(r$message, "`data: adtte_sub` names no data row (the data rows: ", fixed = TRUE)
    expect_match(r$message, "Add the row to the report's `data:`: `- {id: adtte_sub, from:", fixed = TRUE)
  }
  # a report with no row at all: the table template's two analyses, each said
  r <- dr_rows(d, c("kind: table", "template:", "  name: tflspec_v1/no_rows", "  by: [TRT01A]"))
  expect_identical(sum(grepl("`data: adsl_sub` names no data row (the data rows: none)", r$message, fixed = TRUE)), 2L)
  # the row given: nothing
  expect_identical(nrow(dr_rows(d, c("kind: table", "template:", "  name: tflspec_v1/no_rows", "  by: [TRT01A]", "data:",
                                     "  - {id: adsl_sub, from: ADSL, population: SAF}"))), 0L)
})

test_that("SR1393, K32: the plain case, a table's row the report adds and no analysis reads (2a)", {
  skip_on_cran()
  d <- dr_study()
  on.exit(unlink(d, recursive = TRUE))
  lb <- c("data:", "  - {id: adlb_sub, from: ADLB, subjects_in: adsl_sub, add: [TRT01A], where: !r PARAMCD == 'ALT' & ABLFL == 'Y'}")
  ts <- c("kind: table", "template:", "  name: tflspec_v1/t_summary", "  population: SAF", "  by: TRT01A", "  continuous: [AVAL]")
  r <- dr_rows(d, c(ts, lb))
  expect_identical(r$level, "warning")
  expect_match(r$message, "the data row `adlb_sub` that the report adds is read by no analysis", fixed = TRUE)
  # CONT reads it: nothing; an analysis of the report's own reads it: nothing
  expect_identical(nrow(dr_rows(d, c(ts, lb, "analysis:", "  - {id: CONT, data: adlb_sub}"))), 0L)
  expect_identical(nrow(dr_rows(d, c(sub("AVAL", "AGE", ts, fixed = TRUE), lb, "analysis:",
                                     "  - {id: LBBL, method: continuous, data: adlb_sub, by: [TRT01A], variables: [AVAL]}"))), 0L)
})

test_that("SR1396, K35: an analysis moved to a row that lacks a step of the template's row is a warning", {
  skip_on_cran()
  d <- dr_study()
  on.exit(unlink(d, recursive = TRUE))
  with_then <- c(dr_row, "    then: !r tte_time('days')")
  # no step at all: the time unit step is the one lacking
  r <- dr_only(dr_rows(d, c(dr_km0(), dr_row, dr_an("km_fit"))), "has no such step")
  expect_identical(r$level, "warning")
  expect_match(r$message, "in the template km_fit reads `adtte_sub`, whose step is `tte_time(\"months\")`;", fixed = TRUE)
  expect_match(r$message, "the report moved it to `adtte2_sub`, which has no such step: write it under `adtte2_sub`'s `then:`, or make the row `from: adtte_sub`.", fixed = TRUE)
  # the same function with another argument, written by the user on purpose: nothing
  expect_identical(nrow(dr_only(dr_rows(d, c(dr_km0(), with_then, dr_an("km_fit"))), "has no such step")), 0L)
  # a row made from the template's row has the step; so has one made from a row on its way
  expect_identical(nrow(dr_rows(d, c(dr_km0(), "data:", "  - {id: adtte2_sub, from: adtte_sub, where: !r AGEGR1 == '<65'}", dr_an("km_fit")))), 0L)
  # with the summary: the checking helpers (tfl_check_groups) are no step, so the three on adtte_sub say nothing;
  # COX, which reads adtte_cmp, lacks its relevel step and says it as written
  r <- dr_only(dr_rows(d, c(dr_km(), with_then, dr_an("km_fit", "KM", "EVENTS", "COX"))), "has no such step")
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "in the template COX reads `adtte_cmp`, whose step is `dplyr::mutate(TRT01A = ", fixed = TRUE)
  expect_match(r$message, "`from: adtte_cmp`", fixed = TRUE)
  expect_identical(nrow(dr_only(dr_rows(d, c(dr_km(), with_then, dr_an("km_fit", "KM", "EVENTS"))), "has no such step")), 0L)
  # an analysis of the report's own, and the table's second row: nothing
  expect_identical(nrow(dr_only(dr_rows(d, c(dr_km0(), with_then, "analysis:", "  - {id: OWN, method: km, data: adtte2_sub, variables: [TRT01A]}")), "has no such step")), 0L)
  expect_identical(nrow(dr_rows(d, c("kind: table", "template:", "  name: tflspec_v1/t_summary", "  population: SAF",
                                     "  by: TRT01A", "  continuous: [AVAL]", "data:",
                                     "  - {id: adlb_sub, from: ADLB, subjects_in: adsl_sub, add: [TRT01A], where: !r PARAMCD == 'ALT'}",
                                     "analysis:", "  - {id: CONT, data: adlb_sub}"))), 0L)
})
