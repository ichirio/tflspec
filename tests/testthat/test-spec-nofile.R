# A study has no spec/codelists.yml: a code list is a report's or a layer's.
# A file still there is not read (one message); no sheet, workbook or YAML
# file has a code list row with no report.  Package sample study.

nf_study <- function(file = TRUE, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  drop_series_codelists(d)
  if (file) {
    writeLines("RACE: [{value: WHITE, label: White}, {value: ASIAN, label: Asian}]",
               file.path(d, "codelists.yml"))
  }
  d
}

# a code list row with no report, as a hand-edited sheet or workbook has it
nf_bad_row <- function() {
  data.frame(output_id = NA_character_, variable = "RACE", value = "WHITE", label = "White",
             order = "1", under = NA_character_, list = NA_character_, stringsAsFactors = FALSE)
}

# the sheet's rows (all text) and one more, with no report
nf_add_bad <- function(cl) {
  new <- cl[1L, , drop = FALSE]
  new[] <- NA_character_
  new$variable <- "RACE"
  new$value <- "WHITE"
  new$label <- "White"
  rbind(cl, new)
}

test_that("a study with spec/codelists.yml is read: the file is not, and says so once", {
  d <- nf_study()
  msgs <- character()
  s <- withCallingHandlers(tfl_read_study_spec(d), message = function(m) {
    msgs <<- c(msgs, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  expect_length(grep("spec/codelists.yml is not read", msgs, fixed = TRUE), 1L)
  expect_match(msgs, "a code list is the study's or a report's", fixed = TRUE)
  expect_match(msgs, "`codelists:` in spec/defaults.yml or the report's file", fixed = TRUE)
  # (the study's own lists are defaults.yml's)
  expect_identical(names(s$codelists), c("SEX", "AGEGR1"))
  # no file, no message
  expect_silent(tfl_read_study_spec(nf_study(file = FALSE)))
})

test_that("tfl_write_study_part() has no codelists part", {
  s <- suppressMessages(tfl_read_study_spec(nf_study()))
  expect_error(tfl_write_study_part(s, "codelists", withr::local_tempfile(fileext = ".yml")),
               "should be one of")
  # (`part` has no default: a call with none stops)
  expect_error(tfl_write_study_part(s), "`part` is required")
})
