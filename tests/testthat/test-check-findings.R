# SR1411 (chapter 5-11): tfl_check_findings() and tfl_check_key(), a report's
# problems in the review's table and the key of its result.  A small study of
# the bundled ADSL with three reports: X-OK, X-ARG (an argument the function
# does not have) and X-COL (a variable the data has not).

cf_report <- function(id, cols = "cols", variable = "SEX", unused = FALSE) {
  c("spec_version: 3", paste0("id: ", id), "kind: table", paste0("label: 'Report ", id, "'"),
    "template:", "  name: [tflspec_v1/page_standard, tflspec_v1/style_table]",
    if (unused) c("codelists:", "  AGEGR1:", "    - value: '<65'"),
    "data:", "  - id: adsl_saf", "    from: ADSL", "    population: SAF",
    "analysis:", "  - id: CAT", "    label: Sex", "    method: categorical", "    data: adsl_saf",
    "    by: [TRT01A]", paste0("    variables: [", variable, "]"),
    "content:", "  - table_plan:", paste0("      ", cols, ": TRT01A"), "      rows:", "        group: variable")
}

cf_study <- function(name = "cf-1") {
  d <- file.path(tempdir(), name)
  unlink(d, recursive = TRUE)
  invisible(tplfig_study(d, "adsl", id = "CF-1", series = "tflspec_v1"))
  o <- file.path(d, "spec", "outputs")
  dir.create(o, recursive = TRUE, showWarnings = FALSE)
  writeLines(cf_report("X-OK"), file.path(o, "X-OK.yml"))
  writeLines(cf_report("X-ARG", cols = "colz"), file.path(o, "X-ARG.yml"))
  writeLines(cf_report("X-COL", variable = "NOCOL"), file.path(o, "X-COL.yml"))
  d
}

test_that("SR1411 the findings are in the review's columns, one row a problem, rows only", {
  skip_if_not_installed("haven")
  d <- cf_study()
  f <- tfl_check_findings(d, "X-OK")
  expect_s3_class(f, "tfl_review")
  expect_identical(names(f), names(.rv("S01", message = "x")))
  expect_false(any(f$level == "error"))
  expect_true(all(f$level %in% c("error", "check", "hand")))
})

test_that("SR1411 a wrong argument name is found without data, with its report and step", {
  skip_if_not_installed("haven")
  d <- cf_study()
  f <- tfl_check_findings(d, "X-ARG", data = FALSE)
  e <- f[f$level == "error", ]
  expect_identical(nrow(e), 1L)
  expect_identical(e$output_id, "X-ARG")
  expect_identical(e$sheet, "tables")
  expect_identical(e$field, "colz")
  expect_identical(e$rule, "CHECK")
  # (a warning with no K-number of its own is "CHECKW": a screen shows warnings by it)
  expect_true(all(f$rule[f$level == "check"] %in% c("CHECK", "CHECKW") | grepl("^K[0-9]+$", f$rule[f$level == "check"])))
  expect_match(e$message, "no argument `colz`", fixed = TRUE)
  # (the report's id is a column of its own, not the message's start)
  expect_false(startsWith(e$message, "X-ARG"))
  # (the other reports are not asked)
  expect_false(any(f$output_id %in% c("X-OK", "X-COL")))
})

test_that("SR1461 SR1411 a wrong word or variable in t_hierarchy's sort_by is a row of the check, and the other reports are checked", {
  skip_if_not_installed("haven")
  d <- cf_study()
  hier <- function(id, sort_by) {
    writeLines(c(paste0("id: ", id), "kind: table", "label: Events", "template:", "  name: tflspec_v1/t_hierarchy",
                 "  population: SAF", "  by: TRT01A", "  hierarchy: [AEBODSYS, AEDECOD]", paste0("  sort_by: ", sort_by)),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  hier("X-WORD", "{AEDECOD: often}")
  hier("X-NAME", "{AESOC: levels}")
  p <- tfl_check_spec(d, adam = FALSE)
  one <- function(id, words) {
    e <- p[p$output_id %in% id & p$level == "error", ]
    expect_identical(sum(grepl(words, e$message, fixed = TRUE)), 1L, info = paste(e$message, collapse = "\n"))
  }
  one("X-WORD", "sort_by (AEDECOD) is one of frequency, levels, risk_diff; the report gives \"often\"")
  one("X-NAME", "sort_by names AESOC, not a variable of hierarchy (AEBODSYS, AEDECOD)")
  one("X-ARG", "no argument `colz`")
  f <- tfl_check_findings(d, "X-WORD", data = FALSE)
  expect_true(any(f$level == "error" & grepl("sort_by (AEDECOD)", f$message, fixed = TRUE)))
})

test_that("SR1411 a variable the data has not is found only with data = TRUE, and data = FALSE reads no data", {
  skip_if_not_installed("haven")
  d <- cf_study()
  off <- tfl_check_findings(d, "X-COL", data = FALSE)
  on <- tfl_check_findings(d, "X-COL", data = TRUE)
  expect_false(any(grepl("NOCOL", off$message, fixed = TRUE)))
  hit <- on[grepl("NOCOL", on$message, fixed = TRUE), ]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$level, "error")
  expect_identical(c(hit$sheet, hit$row, hit$field), c("analyses", "CAT", "variables"))
  # (every row of data = FALSE is in data = TRUE)
  expect_true(all(off$message %in% on$message))
  # the same rows when the data files are not there at all
  unlink(file.path(d, "adam"), recursive = TRUE)
  expect_identical(tfl_check_findings(d, "X-COL", data = FALSE)$message, off$message)
})

test_that("SR1411 an unsaved edit is seen: a report held in memory, and the study as the caller holds it", {
  skip_if_not_installed("haven")
  d <- cf_study()
  expect_false(any(tfl_check_findings(d, "X-OK")$level == "error"))
  o <- tfl_read_output(file.path(d, "spec", "outputs", "X-OK.yml"))
  o$content[[1L]]$args$colz <- o$content[[1L]]$args$cols
  o$content[[1L]]$args$cols <- NULL
  f <- tfl_check_findings(d, "X-OK", reports = list(o))
  expect_identical(f$field[f$level == "error"], "colz")
  # (a report with a new id is one more)
  o2 <- o
  o2$id <- "X-NEW"
  f2 <- tfl_check_findings(d, "X-NEW", reports = list(o2))
  expect_identical(unique(f2$output_id[f2$level == "error"]), "X-NEW")
  # (the study object: its edit, not the folder's file)
  st <- tfl_read_study_spec(d)
  st$data$populations[[1L]]$where <- tfl_r("SAFFL ==")
  g <- tfl_check_findings(st, character(), study_wide = TRUE)
  expect_true(any(g$level == "error" & is.na(g$output_id)))
  expect_false(any(tfl_check_findings(d, character(), study_wide = TRUE)$level == "error"))
})

test_that("SR1411 the study's own rows come once, whatever reports are asked", {
  skip_if_not_installed("haven")
  d <- cf_study()
  st <- tfl_read_study_spec(d)
  st$data$populations[[1L]]$where <- tfl_r("SAFFL ==")
  one <- tfl_check_findings(st, "X-OK", study_wide = FALSE)
  expect_false(any(is.na(one$output_id)))
  both <- tfl_check_findings(st, c("X-OK", "X-ARG"), study_wide = TRUE)
  wide <- both[is.na(both$output_id), ]
  expect_gt(nrow(wide), 0L)
  expect_identical(nrow(wide), nrow(unique(wide[c("level", "message")])))
  expect_true(any(wide$level == "error"))
  only <- tfl_check_findings(st, character(), study_wide = TRUE)
  expect_true(all(is.na(only$output_id)))
  expect_identical(sort(only$message), sort(wide$message))
})

test_that("SR1411 the key changes with the report, a code list it uses and a default, and not with another report", {
  skip_if_not_installed("haven")
  d <- cf_study()
  k <- tfl_check_key(d)
  expect_identical(names(k), c("X-ARG", "X-COL", "X-OK"))
  expect_true(all(nchar(k) == 16L))
  expect_identical(tfl_check_key(d), k)
  expect_identical(tfl_check_key(d, "X-OK"), k["X-OK"])
  # another report changed: not this one's
  writeLines(cf_report("X-COL", variable = "AGE"), file.path(d, "spec", "outputs", "X-COL.yml"))
  k2 <- tfl_check_key(d)
  expect_identical(k2[["X-OK"]], k[["X-OK"]])
  expect_identical(k2[["X-ARG"]], k[["X-ARG"]])
  expect_false(identical(k2[["X-COL"]], k[["X-COL"]]))
  # the report itself, held in memory
  o <- tfl_read_output(file.path(d, "spec", "outputs", "X-OK.yml"))
  o$label <- "Another label"
  expect_false(identical(tfl_check_key(d, "X-OK", reports = list(o))[["X-OK"]], k[["X-OK"]]))
  # a code list, and a default (the study's rounding)
  st <- tfl_read_study_spec(d)
  st$codelists$SEX <- c(F = "Woman", M = "Man")
  expect_false(identical(tfl_check_key(st, "X-OK")[["X-OK"]], k[["X-OK"]]))
  st <- tfl_read_study_spec(d)
  st$options$rounding <- "r"
  expect_false(identical(tfl_check_key(st, "X-OK")[["X-OK"]], k[["X-OK"]]))
  # the report's series copy: a file of it
  sf <- list.files(file.path(d, "spec", "series", "tflspec_v1"), recursive = TRUE, full.names = TRUE)[1L]
  writeLines(c(readLines(sf), "# a change"), sf)
  expect_false(identical(tfl_check_key(d, "X-OK")[["X-OK"]], k2[["X-OK"]]))
  expect_error(tfl_check_key(d, "NOPE"), "no report")
})

test_that("SR1411 a study folder with ( + [ in its name works", {
  skip_if_not_installed("haven")
  d <- cf_study("Study (1)+[a]")
  expect_identical(tfl_check_findings(d, "X-ARG")$field[1L], "colz")
  expect_identical(length(tfl_check_key(d)), 3L)
})

test_that("SR1411 the datasets are kept between calls with keep_data, and let go by a call without", {
  skip_if_not_installed("haven")
  d <- cf_study()
  expect_false(.data_keep$on)
  tfl_check_findings(d, "X-COL", data = TRUE, keep_data = TRUE)
  expect_true(.data_keep$on)
  expect_gt(length(.data_keep$files), 0L)
  f <- tfl_check_findings(d, "X-COL", data = TRUE, keep_data = TRUE)
  expect_true(any(grepl("NOCOL", f$message, fixed = TRUE)))
  # a file that changed is read again
  p <- names(.data_keep$files)[1L]
  Sys.setFileTime(p, Sys.time() + 5)
  g <- tfl_check_findings(d, "X-COL", data = TRUE, keep_data = TRUE)
  expect_true(any(grepl("NOCOL", g$message, fixed = TRUE)))
  tfl_check_findings(d, "X-OK")
  expect_false(.data_keep$on)
  expect_length(.data_keep$files, 0L)
})

test_that("SR1411 tfl_check_spec() still gives its own columns", {
  skip_if_not_installed("haven")
  d <- cf_study()
  p <- tfl_check_spec(d, "X-ARG", adam = FALSE)
  expect_identical(names(p), c("output_id", "part", "item", "level", "message", "settled_by"))
})

test_that("SR1411 the same findings come on every call, also the warning given once a session", {
  skip_if_not_installed("haven")
  d <- cf_study()
  writeLines(cf_report("X-UNU", unused = TRUE), file.path(d, "spec", "outputs", "X-UNU.yml"))
  a <- tfl_check_findings(d, "X-UNU")
  expect_true(any(grepl("used by no step", a$message, fixed = TRUE)))
  b <- tfl_check_findings(d, "X-UNU")
  expect_identical(b$message, a$message)
  expect_true(all(a$message %in% tfl_check_findings(d, "X-UNU", data = TRUE)$message))
})

test_that("SR1411 a finding on a data row names the data rows' sheet and the row, one on an analysis its own", {
  skip_if_not_installed("haven")
  d <- cf_study()
  f <- file.path(d, "spec", "outputs", "X-ROW.yml")
  # (a dataset the study has not)
  writeLines(sub("from: ADSL", "from: ADXX", cf_report("X-ROW"), fixed = TRUE), f)
  e <- tfl_check_findings(d, "X-ROW")
  e <- e[e$level == "error", ]
  expect_gt(nrow(e), 0L)
  expect_identical(unique(e$area), "ard")
  expect_identical(unique(e$sheet), "analysis_data")
  expect_identical(c(unique(e$row), unique(e$field)), c("adsl_saf", "from"))
  # (a data row the report adds to its template's that nothing reads, K32)
  writeLines(c("id: X-ADD", "kind: table", "label: Added", "template:", "  name: tflspec_v1/t_summary",
               "  population: SAF", "  by: TRT01A", "  categorical: [SEX]",
               "data:", "  - id: adsl_old", "    from: ADSL", "    where: !r AGE >= 65"),
             file.path(d, "spec", "outputs", "X-ADD.yml"))
  k <- tfl_check_findings(d, "X-ADD")
  k <- k[k$rule == "K32", ]
  expect_identical(c(k$area, k$sheet, k$row), c("ard", "analysis_data", "adsl_old"))
  # (the template's row given again with another analysis set than its argument)
  f <- file.path(d, "spec", "outputs", "X-ADD.yml")
  writeLines(sub("where: !r AGE >= 65", "population: ITT", sub("adsl_old", "adsl_sub", readLines(f)), fixed = TRUE), f)
  k <- tfl_check_findings(d, "X-ADD")
  k <- k[grepl("the report's own row adsl_sub", k$message, fixed = TRUE), ]
  expect_identical(c(k$area, k$sheet, k$row, k$field), c("ard", "analysis_data", "adsl_sub", "population"))
})

test_that("SR1411 the place of every kind of finding on a data row or an analysis", {
  o <- list(ard = list(analysis_data = list(list(id = "adsl_sub"))))
  at <- function(part, item, message = "") unlist(.check_place(part, item, o, "table", message))
  p <- function(sheet, row, field) c(area = "ard", sheet = sheet, row = row, field = field)
  expect_identical(at("ard", "adsl_sub / where"), p("analysis_data", "adsl_sub", "where"))
  expect_identical(at("ard", "analysis_data adsl_sub"), p("analysis_data", "adsl_sub", ""))
  expect_identical(at("ard", "CAT$by"), p("analyses", "CAT", "by"))
  expect_identical(at("template", "data: adsl_sub"), p("analysis_data", "adsl_sub", ""))
  expect_identical(at("template", "analysis: A, B: data"), p("analyses", "A", "data"))
  expect_identical(at("data", "data$population"), p("analysis_data", "", "population"))
  expect_identical(at("data", "data$adsl_sub"), p("analysis_data", "adsl_sub", "population"))
})

test_that("SR1411 a report's data checks read the ARD definition of that report once, no other report's", {
  skip_if_not_installed("haven")
  d <- cf_study()
  real <- .ard_spec_of_study
  asked <- list()
  local_mocked_bindings(.ard_spec_of_study = function(study, output_id = NULL, ..., any_record = TRUE) {
    if (!any_record) asked[[length(asked) + 1L]] <<- output_id
    real(study, output_id = output_id, ..., any_record = any_record)
  })
  tfl_check_findings(d, "X-OK", data = TRUE)
  expect_identical(asked, list("X-OK"))
})
