# SR0612 (functional spec 10-1-2-6): the study_codelists sheet turned back
# into YAML stops when a code list the study had and a report refers to is gone.
# Fictional data only.

# a small study folder: one report that refers to the study's lists SEX (the
# series has a list of that name too) and ARMS (the study's alone)
sr0612_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c(paste0("spec_version: ", tflspec:::.spec_version), "study_id: SR-12", "title: gone",
               "settings:", "  output_path: output/tfl", "  program_dir: programs/tfl",
               "keys:", "  id: USUBJID"), file.path(d, "study.yml"))
  writeLines(c("datasets:", "  - dataset: ADSL", "    level: ADaM", "    path: adam/adsl.xpt",
               "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
               "    label: Safety Population"), file.path(d, "spec", "data.yml"))
  writeLines(c("codelists:", "  SEX: [{value: F, label: Female}, {value: M, label: Male}]",
               "  ARMS: [{value: A, label: Arm A}, {value: B, label: Arm B}]"),
             file.path(d, "spec", "defaults.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("id: T-1", "kind: table", "label: One", "common: {population: SAF}",
               "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
               "codelists:", "  SEX: {list: SEX}", "  TRT01A: {list: ARMS}",
               "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}"),
             file.path(d, "spec", "outputs", "T-1.yml"))
  d
}

sr0612_files <- function(d) {
  f <- list.files(d, recursive = TRUE, full.names = TRUE)
  stats::setNames(unname(tools::md5sum(f)), f)
}

test_that("SR0612 a code list that a report refers to, gone from the study_codelists sheet, stops with nothing written", {
  d <- sr0612_study()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  expect_true(all(c("SEX", "ARMS") %in% sh$study_codelists$name))
  # (the same sheets back over the study: nothing is gone)
  expect_no_error(suppressMessages(tfl_yaml_from_sheets(sh, d, overwrite = TRUE)))
  before <- sr0612_files(d)
  # ARMS: the study's alone
  sh1 <- sh
  sh1$study_codelists <- sh$study_codelists[sh$study_codelists$name != "ARMS", ]
  expect_error(tfl_yaml_from_sheets(sh1, d, overwrite = TRUE),
               "code list ARMS (report T-1) is in spec/defaults.yml", fixed = TRUE)
  expect_error(tfl_yaml_from_sheets(sh1, d, overwrite = TRUE), "Put the list back", fixed = TRUE)
  expect_identical(sr0612_files(d), before)
  # SEX: the series has a list of the same name, and still the study's is not lost in silence
  sh2 <- sh
  sh2$study_codelists <- sh$study_codelists[sh$study_codelists$name != "SEX", ]
  expect_error(tfl_yaml_from_sheets(sh2, d, overwrite = TRUE), "code list SEX (report T-1)", fixed = TRUE)
  expect_identical(sr0612_files(d), before)
})

test_that("SR0612 a list the study never had, or one no report refers to, is not stopped", {
  d <- sr0612_study()
  sh <- suppressMessages(tfl_sheets_from_yaml(d))
  # no report refers to it: dropping the list from the sheet is allowed
  sh$table$codelists <- sh$table$codelists[!sh$table$codelists$variable %in% "TRT01A", ]
  sh$study_codelists <- sh$study_codelists[sh$study_codelists$name != "ARMS", ]
  expect_no_error(suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, d, overwrite = TRUE))))
})
