# The options tflspec reads are one table (.tflspec_options), the same list
# the code reads and ?tflspec_code_options shows (tflspec#1179 E2)

test_that("every option the code reads is in the table", {
  r <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(r), "the package source is not here")
  src <- unlist(lapply(list.files(r, "[.]R$", full.names = TRUE), readLines,
                       warn = FALSE))
  src <- src[!grepl("^[[:space:]]*#", src)]
  used <- unique(unlist(regmatches(
    src, gregexpr("[\"](tflspec|rtfreporter)[.][a-z_0-9]+[\"]", src))))
  used <- gsub("\"", "", used)
  # (rtfreporter.page.<key> is built, not named; a prefix is not an option)
  expect_setequal(setdiff(used, .tflspec_options$option),
                  character())
  expect_false(anyDuplicated(.tflspec_options$option) > 0L)
})

test_that("the code context's options are the table's context rows", {
  expect_setequal(unname(.code_context_options),
                  .tflspec_options$option[.tflspec_options$context])
})

test_that("a default the code needs is read from the table", {
  expect_identical(.option_default("rtfreporter.ard_pipe"), "|>")
  expect_identical(.option_default("rtfreporter.font_size_half_points"), 18)
  expect_null(.option_default("tflspec.paths"))
  expect_error(.option_default("tflspec.nope"), "no such option")
})

test_that("the help page lists every option", {
  db <- tryCatch(tools::Rd_db("tflspec"), error = function(e) NULL)
  skip_if(is.null(db) || is.null(db[["tflspec_code_options.Rd"]]),
          "the installed help is not here")
  txt <- paste(unlist(lapply(db[["tflspec_code_options.Rd"]], as.character)),
               collapse = "")
  for (o in .tflspec_options$option) {
    expect_true(grepl(o, txt, fixed = TRUE), info = o)
  }
})

test_that("one accessor reads a code option by name, one sets it and gives the old values", {
  withr::local_options(tflspec.study_setup = NULL)
  old0 <- .ctx_set(list(plain_ns = TRUE))
  on.exit(.ctx_set(old0), add = TRUE)
  old <- .ctx_set(list(study_setup = TRUE, plain_ns = NULL))
  expect_true(.ctx("study_setup"))
  expect_null(.ctx("plain_ns"))
  .ctx_set(old)
  expect_null(.ctx("study_setup"))
  expect_true(.ctx("plain_ns"))
  expect_error(.ctx_set(list(nope = 1)), "names only")
})

test_that("SR0935 tflspec's own hand-off values are not read from the session's options", {
  withr::local_options(tflspec.plain_ns = TRUE, tflspec.user_attached = "dplyr")
  expect_null(.ctx("plain_ns"))
  expect_null(.ctx("user_attached"))
  sp <- tfl_ard_spec(list(
    study = data.frame(key = "id", value = "USUBJID"),
    datasets = data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"),
    populations = data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
    analyses = data.frame(output_id = "T1", analysis_id = "AGE", method = "continuous",
                          population_id = "SAF", by = "TRT01A", variables = "AGE")))
  code <- tfl_ard_code(sp)
  withr::local_options(tflspec.plain_ns = NULL, tflspec.user_attached = NULL)
  expect_identical(tfl_ard_code(sp), code)
  expect_true(any(code == "library(dplyr)"))
})
