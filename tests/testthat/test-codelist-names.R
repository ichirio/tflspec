# SR1385 (2-3-2-1) and SR0930 (3-22-4): `study$codelists$X` for a list the
# study has not got stops, naming X, the lists there are and where to write
# one -- in a program that is run, in the preview's evaluation and in
# tfl_check_spec() -- and never gives another list whose name starts with X
# (RACE must not give RACEGR1).  A template's own default that names a
# missing list is left out.  The package's fictional adsl only.

cn_study <- function(env = parent.frame()) {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "CN-1"))
  copy_series_templates(d, series = "tflspec_v1")
  drop_series_codelists(d)
  # (SEX and RACEGR1: no RACE, but a list that RACE starts)
  cat(c("codelists:", "  SEX: [{value: F, label: Female}, {value: M, label: Male}]",
        "  RACEGR1: [{value: WHITE, label: White}, {value: OTHER, label: Other}]", ""),
      sep = "\n", file = file.path(d, "spec", "defaults.yml"), append = TRUE)
  d
}

# the study's setup, study_setup.R, as it is written, run by a child R from the study folder with
# `lines` after it (what a program does after `source("programs/study_setup.R")`): what it printed
cn_child <- function(d, lines) {
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  st <- tfl_read_study_spec(d)
  dir.create(file.path(d, "programs"), showWarnings = FALSE)
  writeLines(tfl_setup_program("study_setup", meta = list(study_id = "CN-1"), study = st),
             file.path(d, "programs", "study_setup.R"))
  writeLines(tfl_helpers_code(), file.path(d, "programs", "study_helpers.R"))
  withr::local_dir(d)
  writeLines(c("library(rtfreporter)", "source('programs/study_setup.R')", lines), "prog.R")
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), "prog.R", stdout = TRUE, stderr = TRUE))
  paste(out, collapse = "\n")
}

test_that("SR1385 a program that reads a list the study has not got stops with the name, the lists there are and where to write one", {
  d <- cn_study()
  out <- cn_child(d, "x <- study$codelists$RACE")
  expect_match(out, "study$codelists$RACE: the study has not got a code list RACE", fixed = TRUE)
  expect_match(out, "it has SEX, RACEGR1", fixed = TRUE)
  expect_match(out, "spec/defaults.yml `codelists:`", fixed = TRUE)
  # (never RACEGR1's labels for RACE; a list that is there is read as before)
  ok <- cn_child(d, c("stopifnot(identical(unname(study$codelists$SEX), c('Female', 'Male')))",
                      "stopifnot(is.null(study$codelists[['RACE']]))",
                      "stopifnot(identical(names(study$codelists), c('SEX', 'RACEGR1')))",
                      # (what programs and a study's own code do with a list: replace, c(), assign, apply, save)
                      "stopifnot(identical(replace(study$codelists$SEX, 'F', 'Fem')[['F']], 'Fem'))",
                      "stopifnot(identical(names(c(Sex = 'x', study$codelists$SEX)), c('Sex', 'F', 'M')))",
                      "study$codelists$NEW <- c(A = 'a'); stopifnot(identical(study$codelists$NEW, c(A = 'a')))",
                      "study$codelists$NEW <- NULL; stopifnot(!'NEW' %in% names(study$codelists))",
                      "stopifnot(length(lapply(study$codelists, length)) == 2L)",
                      "invisible(capture.output(str(study$codelists), print(study$codelists)))",
                      "saveRDS(study$codelists, 'cl.rds'); stopifnot(identical(names(readRDS('cl.rds')), c('SEX', 'RACEGR1')))",
                      "cat('read-ok')"))
  expect_match(ok, "read-ok", fixed = TRUE)
})

test_that("SR1385 the preview's evaluation of the report's own reference stops the same way, no part match", {
  d <- cn_study()
  st <- tfl_read_study_spec(d)
  lists <- st$codelists
  expect_true("RACEGR1" %in% names(lists))
  expect_error(tflspec:::.study_refs_eval(list(tfl_item("plan_labels", list(RACE = tfl_r("study$codelists$RACE")))), lists),
               "study$codelists$RACE: the study has not got a code list RACE (it has SEX, RACEGR1)", fixed = TRUE)
  got <- tflspec:::.study_refs_eval(list(tfl_item("plan_labels", list(SEX = tfl_r("study$codelists$SEX")))), lists)
  expect_identical(names(got[[1L]]$args$SEX), c("F", "M"))
})

test_that("SR1385 tfl_check_spec() gives the error row for the report's own reference, RACEGR1 not taken for RACE", {
  d <- cn_study()
  writeLines(c("id: CN-B", "kind: table", "label: A table", "template:", "  name: tflspec_v1/t_summary",
               "  population: SAF", "  by: [SEX]", "  categorical: [AGEGR1]",
               "  value_labels:", "    RACE: !r study$codelists$RACE"),
             file.path(d, "spec", "outputs", "CN-B.yml"))
  p <- tfl_check_spec(d, output_id = "CN-B", adam = FALSE)
  r <- p[grepl("study\\$codelists\\$RACE", p$message), , drop = FALSE]
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_match(r$message, "names the study's list RACE, which the study has not got", fixed = TRUE)
  expect_match(r$message, "spec/defaults.yml `codelists:`", fixed = TRUE)
  expect_match(r$message, "SEX, RACEGR1", fixed = TRUE)
})

test_that("SR0930 a template's own default that names a missing list is left out: resolved, checked, and the program runs", {
  d <- cn_study()
  suppressMessages(copy_series_templates(d, "tflspec_v1/t_dm_baseline"))
  writeLines(c("id: CN-C", "kind: table", "label: Demographics", "template:", "  name: tflspec_v1/t_dm_baseline",
               "  population: SAF", "  by: SEX", "  continuous: [AGE]", "  categorical: [SEX]"),
             file.path(d, "spec", "outputs", "CN-C.yml"))
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_outputs(d)[["CN-C"]], st)
  lab <- Filter(function(it) identical(it$fn, "plan_labels"), ro$content)
  vals <- if (length(lab)) names(lab[[1L]]$args) else character()
  expect_false("RACE" %in% vals)
  expect_true("SEX" %in% vals)
  p <- tfl_check_spec(d, output_id = "CN-C", adam = FALSE)
  expect_false(any(grepl("study\\$codelists\\$(RACE|ETHNIC)", p$message)))
  expect_true(all(p$level[grepl("codelist", p$message)] != "error"))
})

test_that("SR1385 the setup of a study with no ADaM section has no line that reads study$, and runs when sourced; the one with data has the line", {
  skip_on_cran()
  d <- withr::local_tempdir()
  dir.create(file.path(d, "programs"))
  bare <- tfl_setup_program("study_setup", meta = list(study_id = "CN-1"), study = NULL)
  expect_false(any(grepl("study$", bare, fixed = TRUE)))
  expect_false(any(grepl("codelists_exact", bare, fixed = TRUE)))
  writeLines(bare, file.path(d, "programs", "study_setup.R"))
  writeLines(tfl_helpers_code(), file.path(d, "programs", "study_helpers.R"))
  withr::local_dir(d)
  # (an empty environment, with the helpers: nothing in it is `study`)
  env <- new.env(parent = globalenv())
  res <- tryCatch({ suppressWarnings(suppressMessages(sys.source("programs/study_setup.R", envir = env))); "ran" },
                  error = function(e) conditionMessage(e))
  expect_identical(res, "ran")
  # (with data: the section is there, and so is the line, after it)
  dd <- cn_study()
  st <- tfl_read_study_spec(dd)
  full <- tfl_setup_program("study_setup", meta = list(study_id = "CN-1"), study = st)
  i <- grep("^study <- list\\(", full)
  j <- grep("^study\\$codelists <- codelists_exact\\(study\\$codelists\\)", full)
  expect_length(j, 1L)
  expect_true(length(i) >= 1L && min(i) < j)
})
