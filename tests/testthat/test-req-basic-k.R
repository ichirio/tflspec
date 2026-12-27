# Basic normal-path tests of the requirements that name the series' and the
# study's files in one definition each (functional spec, tfl_dev
# spec/tflspec/01-template-spec.md 1-1-1-6 and 04-study-spec.md 4-1-10),
# named by their IDs.  One check of each requirement only; the edges and
# errors come after the spec settles.  Fictional data only.

test_that("SR0911 the series' folders and files are named by inst/spec/series_layout.yml", {
  y <- yaml::read_yaml(system.file("spec", "series_layout.yml", package = "tflspec"))
  v <- tflspec:::.series_layout()
  expect_identical(names(v), names(y))
  expect_identical(unname(v), unname(vapply(y, as.character, "")))
  # the finders take their names from it
  expect_identical(tflspec:::.series_spec_file(), y$spec)
  expect_identical(tflspec:::.series_templates_dir(), y$templates)
  expect_identical(tflspec:::.series_functions_dir(), y$functions)
  expect_identical(tflspec:::.series_template_file("s", "demog"),
                   file.path("s", y$templates, "demog.yml"))
  # the bundled series is laid out by it
  s <- system.file("series", "tflspec_v1", package = "tflspec")
  expect_true(file.exists(tflspec:::.series_spec_file(s)))
  expect_true(dir.exists(tflspec:::.series_templates_dir(s)))
})

test_that("SR0912 the study's SPEC files and folders are named by inst/spec/study_files.yml", {
  y <- yaml::read_yaml(system.file("spec", "study_files.yml", package = "tflspec"))
  v <- tflspec:::.study_files()
  expect_identical(names(v), c(names(y$study), names(y$spec)))
  expect_identical(as.vector(v), unname(c(unlist(y$study), unlist(y$spec))))
  expect_identical(attr(v, "where"), rep(c("study", "spec"), c(length(y$study), length(y$spec))))
  expect_identical(tflspec:::.study_file("options"), "options.yml")
  # study.yml in the study folder, the others in its SPEC folder
  expect_identical(tflspec:::.study_path("study", "d"), file.path("d", "study.yml"))
  expect_identical(tflspec:::.study_path("data", "d"),
                   file.path("d", tfl_study_layout()[["spec"]], "data.yml"))
  # the readers find a study's files by it
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(dirname(tflspec:::.study_path("defaults", d)), recursive = TRUE, showWarnings = FALSE)
  writeLines("codelists:\n  SEX: [{value: F, label: Female}]", tflspec:::.study_path("defaults", d))
  st <- tfl_read_study_spec(d)
  expect_identical(st$study$study_id, "S-1")
  expect_true("SEX" %in% names(st$codelists))
})
