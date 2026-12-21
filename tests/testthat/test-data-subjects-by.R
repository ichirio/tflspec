# A records row's `subjects_by` (spec 1-10-3-2): the columns the subjects of
# its `subjects_in` are kept by, the study's subject key (USUBJID) when not
# given.  The program's join, the definition's checks and the data check.
# Fictional data only (the package's sample ADaM data).

# The ARD program of T-14-1-1 with the data row `data` and an analysis of it
# added (the program's text), or the error's message
sb_code <- function(d, data) {
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  o0 <- tfl_read_output(f)
  on.exit(tfl_write_output(o0, f), add = TRUE)
  o <- o0
  o$ard$analysis_data[[length(o$ard$analysis_data) + 1L]] <- data
  o$ard$analyses[[length(o$ard$analyses) + 1L]] <- list(
    id = "SB", method = "cards::ard_tabulate", data = data$id, by = "TRT01A", variables = "AESEV")
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  tryCatch(paste(suppressWarnings(suppressMessages(
    tfl_ard_code(st, output_id = "T-14-1-1", save = FALSE))), collapse = "\n"),
    error = function(e) paste("ERROR:", conditionMessage(e)))
}

sb_study <- function() {
  root <- tempfile("tflspec-sb")
  dir.create(root)
  as_study(root)
}

sb_row <- list(id = "adae_x", from = "ADAE", subjects_in = "adsl_sub")

test_that("1-10-3-2: no subjects_by is the subject key; subjects_by changes the join's by", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- sb_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  none <- sb_code(d, sb_row)
  expect_false(startsWith(none, "ERROR:"))
  expect_match(none, "inner_join(\n    select(adsl_sub, USUBJID),\n    by = \"USUBJID\",", fixed = TRUE)
  # the subject key written out is the same program as none
  expect_identical(sb_code(d, c(sb_row, list(subjects_by = "USUBJID"))), none)
  two <- sb_code(d, c(sb_row, list(subjects_by = list("STUDYID", "USUBJID"))))
  expect_match(two, "inner_join(\n    select(adsl_sub, STUDYID, USUBJID),\n    by = c(\"STUDYID\", \"USUBJID\"),",
               fixed = TRUE)
})

test_that("1-10-3-2: subjects_by without subjects_in, or not a name, is an error naming the row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- sb_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  # (subjects_in none; a blank one is adsl_sub's, SR0237: its subjects kept by
  # subjects_by)
  expect_match(sb_code(d, list(id = "adae_x", from = "ADAE", subjects_in = "none", subjects_by = "STUDYID")),
               "analysis_data T-14-1-1 / adae_x: `subjects_by` (STUDYID) is the columns the subjects of `subjects_in` are kept by, and the row has no `subjects_in`",
               fixed = TRUE)
  expect_match(sb_code(d, list(id = "adae_x", from = "ADAE", subjects_by = "STUDYID")),
               "inner_join(\n    select(adsl_sub, STUDYID),\n    by = \"STUDYID\",", fixed = TRUE)
  expect_match(sb_code(d, c(sb_row, list(subjects_by = "not a name"))),
               "analysis_data T-14-1-1 / adae_x: `subjects_by` 'not a name' is not a variable name",
               fixed = TRUE)
})

test_that("1-10-3-2: tfl_check_spec(): a subjects_by column missing from either data is an error", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- sb_study()
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  o <- tfl_read_output(f)
  o$ard$analysis_data <- c(o$ard$analysis_data, list(
    # (adsl_sub keeps ADSL's columns; AESEV is ADAE's only, XYZ no one's,
    # ADSLX made by the row's derive -- after the join: not there yet)
    c(sb_row, list(subjects_by = list("STUDYID", "USUBJID"))),
    list(id = "adae_y", from = "ADAE", subjects_in = "adsl_sub", subjects_by = list("USUBJID", "AESEV")),
    list(id = "adae_z", from = "ADAE", subjects_in = "adsl_sub", subjects_by = list("XYZ"))))
  tfl_write_output(o, f)
  p <- tfl_check_spec(d, "T-14-1-1")
  sb <- p[grepl("subjects_by", p$message, fixed = TRUE), , drop = FALSE]
  expect_setequal(sb$item, c("analysis_data adae_y", "analysis_data adae_z"))
  expect_true(all(sb$level == "error"))
  expect_true(any(sb$message ==
    "analysis_data T-14-1-1 / adae_y: `subjects_by` AESEV is not a column of the data of `subjects_in` (adsl_sub)"))
  expect_true(any(sb$message ==
    "analysis_data T-14-1-1 / adae_z: `subjects_by` XYZ is not a column of the row's data (ADAE)"))
  expect_true(any(sb$message ==
    "analysis_data T-14-1-1 / adae_z: `subjects_by` XYZ is not a column of the data of `subjects_in` (adsl_sub)"))
  # no data check: none of these rows
  p0 <- tfl_check_spec(d, "T-14-1-1", adam = FALSE)
  expect_false(any(grepl("is not a column of", p0$message, fixed = TRUE)))
})

test_that("1-10-3-2: subjects_by is a data row key and an analysis_data column", {
  expect_identical(match("subjects_by", tflspec:::.ard_spec_sheets$analysis_data),
                   match("subjects_in", tflspec:::.ard_spec_sheets$analysis_data) + 1L)
  d <- tfl_arg_defs(fn = "data")
  expect_true("subjects_by" %in% d$name)
  expect_identical(d$only_with[[which(d$name == "subjects_by")]], "subjects_in")
  cols <- tfl_spec_columns("analysis_data")$column
  expect_identical(match("subjects_by", cols), match("subjects_in", cols) + 1L)
})
