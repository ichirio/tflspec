# What a mistake says (tflspec#1463): a typo in a template parameter or an
# unknown report stops the ARD of that report, and the text names the nearest
# name; a wrong template or series name is not "not copied".  Fictional data.

cm_study <- function(report = NULL) {
  d <- file.path(tempfile("cm"), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  dir.create(file.path(d, "spec", "series"))
  file.copy(system.file("series", "tflspec_v1", package = "tflspec"),
            file.path(d, "spec", "series"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: CM-1", "keys: {id: USUBJID}"), file.path(d, "study.yml"))
  writeLines(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.rds}",
               "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
               "    label: Safety Population"), file.path(d, "spec", "data.yml"))
  writeLines(c("rounding: sas", "tokens: {COMPANY: Acme Corp}"), file.path(d, "spec", "options.yml"))
  writeLines(report %||% c("id: T-1", "kind: table", "label: Demo", "template:",
                           "  name: tflspec_v1/t_summary", "  from: ADSL", "  population: SAF",
                           "  by: [TRT01A]", "  continuous: [AGE]", "  categorical: [SEX]"),
             file.path(d, "spec", "outputs", "T-1.yml"))
  d
}

test_that("a mistyped template parameter stops the ARD of its report and says the nearest name", {
  d <- cm_study(c("id: T-1", "kind: table", "label: Demo", "template:", "  name: tflspec_v1/t_summary",
                  "  from: ADSL", "  population: SAF", "  by: [TRT01A]", "  continous: [AGE]"))
  s <- tfl_read_study_spec(d)
  expect_error(suppressWarnings(tfl_ard_code(s, output_id = "T-1", save = FALSE, dir = d)),
               "T-1: its template cannot be filled in.*no argument continous \\(did you mean `continuous`\\?\\)")
  expect_error(suppressWarnings(tfl_build_ard(s, dir = d, save = FALSE)), "T-1: its template cannot be filled in")
  # the view of the app goes on: a warning, the report kept as it is
  expect_warning(x <- tfl_sheets_from_spec(s, tfl_read_outputs(d), templates = "expand"),
                 "kept as it is")
  expect_true(is.list(x))
})

test_that("an unknown report id is said, not an empty result", {
  d <- cm_study()
  s <- tfl_read_study_spec(d)
  expect_error(tfl_ard_code(s, output_id = "T-9", save = FALSE, dir = d), "no report 'T-9'.*Its reports: T-1")
  expect_error(tfl_build_ard(s, dir = d, output_id = "T-9", save = FALSE), "no report 'T-9'")
})

test_that("a wrong template or series name is no 'not copied'", {
  chk <- function(rep) tfl_check_spec(cm_study(rep))$message
  base <- c("id: T-1", "kind: table", "label: Demo", "template:", "  name: %s", "  from: ADSL",
            "  population: SAF", "  by: [TRT01A]", "  continuous: [AGE]")
  m <- chk(sprintf(base, "tflspec_v1/t_sumary"))
  expect_match(m, "series tflspec_v1 has no template t_sumary \\(did you mean tflspec_v1/t_summary\\?\\)")
  expect_false(any(grepl("not copied", m)))
  m <- chk(sprintf(base, "tflspec_v9/t_summary"))
  expect_match(m, "no series tflspec_v9 \\(did you mean tflspec_v1\\?\\)")
})

test_that("a folder with no study.yml is named; a study.yml with no spec_version is one line", {
  d <- cm_study()
  file.remove(file.path(d, "study.yml"))
  r <- tfl_check_spec(d)
  expect_match(r$message[r$part == "study"], "has no study.yml", fixed = TRUE)
  writeLines("study_id: CM-1", file.path(d, "study.yml"))
  m <- conditionMessage(tryCatch(tfl_read_study_spec(d), error = identity))
  expect_match(m, "write `spec_version: 3` in study.yml", fixed = TRUE)
  expect_lt(length(strsplit(m, "\n")[[1L]]), 3L)
})

test_that("small messages: kind, run_output id, missing ARD file, missing package", {
  expect_error(tflspec:::.output_new("T-1", kind = "tabel"), "kind. is not one of.*did you mean `table`", perl = TRUE)
  d <- cm_study()
  expect_error(tfl_run_output("T-9", dir = d), "no report 'T-9'.*Its reports: T-1")
  expect_error(tfl_read_ard(file.path(tempdir(), "none.rds")), "no file")
  expect_error(tflspec:::.ard_need("nopkgxyz", "tfl_x()"), "Install it: install.packages(\"nopkgxyz\")", fixed = TRUE)
})

test_that("the check, with the data readable, names a wrong dataset or column with the nearest name", {
  rep <- function(...) c("id: T-1", "kind: table", "label: Demo", "template:", "  name: tflspec_v1/t_summary",
                         "  population: SAF", ...)
  ok <- tfl_check_spec(cm_study(rep("  from: ADSL", "  by: [TRT01A]", "  continuous: [AGE]")))
  expect_identical(nrow(ok), 0L)
  m <- tfl_check_spec(cm_study(rep("  from: ADSLL", "  by: [TRT01A]", "  continuous: [AGE]")))$message
  expect_match(m, "`from` ADSLL is neither a dataset of the study", fixed = TRUE)
  expect_match(m, "Did you mean `ADSL`?", fixed = TRUE)
  m <- tfl_check_spec(cm_study(rep("  from: ADSL", "  by: [TRT01A]", "  continuous: [AGEE]")))$message
  expect_match(m, "T-1: analysis AGEE: `variables` AGEE is not a column of adsl_sub. Did you mean `AGE`?", fixed = TRUE)
  m <- tfl_check_spec(cm_study(rep("  from: ADSL", "  by: [TRT01]", "  continuous: [AGE]")))$message
  expect_true(any(grepl("`by` TRT01 is not a column", m, fixed = TRUE)))
})

test_that("a count of subjects names its row by `variables`: no column looked for, its `by` still is", {
  msg <- function(method, by) {
    d <- cm_study(c("id: T-1", "kind: table", "label: Demo", "template:", "  name: tflspec_v1/t_summary",
                    "  population: SAF", "  from: ADSL", "  by: [TRT01A]", "  continuous: [AGE]", "analysis:",
                    sprintf("  - {id: ADDED, method: %s, data: adsl_sub, by: %s, variables: Any}", method, by)))
    grep("is not a column of", tfl_check_spec(d)$message, value = TRUE, fixed = TRUE)
  }
  expect_length(msg("subjects", "TRT01A"), 0L)
  expect_match(msg("subjects", "TRT01"), "`by` TRT01 is not a column", fixed = TRUE)
  expect_match(msg("categorical", "TRT01A"), "`variables` Any is not a column", fixed = TRUE)
})

test_that("... and so does a method of the study's own series that counts subjects", {
  d <- cm_study(c("id: T-1", "kind: table", "label: Demo", "template:", "  name: tflspec_v1/t_summary",
                  "  population: SAF", "  from: ADSL", "  by: [TRT01A]", "  continuous: [AGE]", "analysis:",
                  "  - {id: ADDED, method: acme_heads, data: adsl_sub, by: TRT01A, variables: Any}"))
  f <- file.path(d, "spec", "series", "tflspec_v1", "ard_methods.yml")
  write(c("  - method: acme_heads", "    label: Heads", "    call: (subjects)", "    kind: categorical",
          "    note: subjects with a record", "    form: subjects"), f, append = TRUE)
  expect_false(any(grepl("is not a column of|acme_heads", tfl_check_spec(d)$message)))
})

test_that("a report whose kind does not fit its template: read works, resolve stops, one check row, a build makes the others", {
  good <- c("id: T-1", "kind: table", "label: Demo", "template:", "  name: tflspec_v1/t_summary",
            "  from: ADSL", "  population: SAF", "  by: [TRT01A]", "  continuous: [AGE]")
  d <- cm_study(sub("kind: table", "kind: figure", good))
  writeLines(sub("T-1", "T-2", good), file.path(d, "spec", "outputs", "T-2.yml"))
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  o <- tfl_read_output(f)
  expect_identical(o$kind, "figure")
  s <- tfl_read_study_spec(d)
  expect_error(tfl_resolve_output(o, s), "T-1: the report is a figure, and its template tflspec_v1/t_summary makes a table",
               class = "tflspec_kind_mismatch")
  expect_error(tfl_template_resolve(o, study = d), "the report is a figure")
  r <- tfl_check_spec(d, output_id = "T-1")
  expect_identical(sum(grepl("the report is a figure, and its template", r$message)), 1L)
  expect_identical(sum(r$level == "error"), 1L)
  # a build over the study: T-2 is made, T-1 is named
  e <- tryCatch(suppressWarnings(tfl_build_ard(s, dir = d, save = TRUE)), error = identity)
  expect_s3_class(e, "tflspec_not_expanded")
  expect_match(conditionMessage(e), "T-1")
  expect_false(grepl("T-2", conditionMessage(e)))
  expect_true(file.exists(file.path(d, "output", "ard", "report", "T-2.rds")))
})
