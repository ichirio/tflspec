# Basic normal-path tests of chapter 4 requirements (functional spec, tfl_dev
# spec/tflspec/04-study-spec.md), named by their IDs.  One check of each
# requirement only; the edges and errors come after the spec settles.  The
# requirements an older test already asserts are mapped to it in
# inst/validation/traceability_matrix.csv.  Fictional data only.

# a copy of the package's sample study (study.yml, defaults.yml, outputs/, series/)
rbj_sample <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  d
}

# ---- 4-1 the study spec

test_that("SR0326 a study spec holds the study's information and settings", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", "title: A sample study", "compound: Drug X",
                       "settings:", "  treatment: TRT01A"))
  st <- tfl_read_study_spec(d)
  expect_identical(st$study$study_id, "S-1")
  expect_identical(st$study$title, "A sample study")
  expect_identical(st$study$compound, "Drug X")
  expect_identical(st$study$settings$treatment, "TRT01A")
})

test_that("SR0328 the study.yml fields are one table: key, type, labels in en and ja, token or not", {
  f <- tfl_study_fields()
  expect_true(all(c("key", "type", "label_en", "label_ja", "token") %in% names(f)))
  expect_true(all(c("study_id", "title", "settings", "tokens") %in% f$key))
  expect_true(f$token[f$key == "study_id"])
  expect_false(f$token[f$key == "settings"])
  expect_true(all(nzchar(f$label_en)) && all(nzchar(f$label_ja)))
  # the reader takes the table's keys
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", "title: x", "phase: '2'", "description: y"))
  expect_no_error(tfl_read_study_spec(d))
})

test_that("SR0334 one part of a study spec is written to its file (tfl_write_study_part())", {
  d <- rbj_sample()
  st <- tfl_read_study_spec(d)
  f <- withr::local_tempfile(fileext = ".yml")
  expect_identical(tfl_write_study_part(st, "toc", f), f)
  expect_true(file.exists(f))
  st <- tfl_study_rounding(st, "r")
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_study_part(st, "options", g)
  expect_identical(yaml::read_yaml(g)$rounding, "r")
})

# ---- 4-3 ADaM

test_that("SR0379 tfl_read_adam() reads a folder of ADaM datasets into a list of data frames by dataset", {
  d <- withr::local_tempdir()
  saveRDS(data.frame(USUBJID = c("1", "2"), SEX = c("F", "M")), file.path(d, "adsl.rds"))
  saveRDS(data.frame(USUBJID = "1", AEDECOD = "Rash"), file.path(d, "adae.rds"))
  x <- tfl_read_adam(d)
  expect_setequal(names(x), c("ADSL", "ADAE"))
  expect_s3_class(x$ADSL, "data.frame")
  expect_identical(x$ADSL$SEX, c("F", "M"))
  y <- tfl_read_adam(list(adsl = data.frame(A = 1)))
  expect_named(y, "ADSL")
})
