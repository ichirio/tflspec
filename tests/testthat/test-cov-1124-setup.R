# Branches of the study's setup and program files (G5-1, G5-3) that no other
# test reaches: the program writer's back-up and states, the company's
# setup seed with no setup code, the attached packages of odd calls, a
# copied template whose retired source is gone, the defaults.yml blocks
# kept, a report's own value read by a template.  Fictional data only.

# a program as the makers write it: a banner with its Generated line
cs_program <- function(body = "x <- 1") {
  c("# ==========", "#  Program    : programs/ard/T-1.R",
    "#  Generated  : tflspec 0.0.0, 2026-01-01", "# ==========", "", body)
}

# ---- the program writer (R/program_writer.R) ----------------------------------

test_that("a new program is written, an untouched one is left, an edited one is rewritten", {
  root <- withr_tempdir()
  f <- file.path(root, "programs", "ard", "T-1.R")
  expect_identical(.put_program(cs_program(), f, root), "written")
  expect_true(any(startsWith(readLines(f), "#  Checksum   :")))
  # (the same code again, the file as it was written: from the cache)
  expect_identical(.put_program(cs_program(), f, root), "unchanged")
  # (the cache forgotten: the file read and found current)
  rm(list = f, envir = .put_cache)
  expect_identical(.put_program(cs_program(), f, root), "unchanged")
  # a new definition over the untouched file
  expect_identical(.put_program(cs_program("x <- 2"), f, root), "written")
  # edited by hand: copied to programs/.edited/ first
  writeLines(c(readLines(f), "y <- 3"), f)
  expect_identical(.put_program(cs_program("x <- 2"), f, root), "rewritten")
  kept <- list.files(file.path(root, "programs", ".edited"))
  expect_length(kept, 1L)
  expect_match(kept, "^ard_T-1_[0-9]{8}-[0-9]{6}[.]R$")
})

test_that("an edited program outside the study folder is backed up by its file name", {
  root <- withr_tempdir()
  other <- withr_tempdir()
  f <- file.path(other, "T-9.R")
  writeLines(c(cs_program(), "# edited"), f)
  dest <- .back_up_edited(f, root)
  # (dirname() turns a Windows path's backslashes into slashes)
  expect_identical(dirname(dest), gsub("\\", "/", file.path(root, "programs", ".edited"), fixed = TRUE))
  expect_match(basename(dest), "^T-9_[0-9]{8}-[0-9]{6}[.]R$")
  expect_true(file.exists(dest))
})

# ---- the setup programs and values ------------------------------------------------

test_that("company_setup.R with no setup code of the company: the header alone", {
  code <- tfl_setup_program("company_setup", meta = list(study_id = "STUDY-X"),
                            standards = list(setup_code = NULL), date = as.Date("2026-01-01"))
  expect_match(code[1L], "^# The company's code \\(")
  expect_identical(code[length(code)], "")
  expect_length(code, 4L)
  # (tflspec's own setup code, the study's id in it)
  own <- tfl_setup_program("company_setup", meta = list(study_id = "STUDY-X"), date = as.Date("2026-01-01"))
  expect_gte(length(own), 4L)
})

test_that("the attached packages: base::library() is read, a call of a call is not", {
  v <- tfl_setup_values(c("base::library(dplyr)", "f <- function() identity", "f()(require(tidyr))"))
  expect_identical(v$attached, c("dplyr", "tidyr"))
})

# ---- a template reads a report's own value -------------------------------------------

test_that("a template's output.<key> reads the report's own value, none when it has none", {
  o <- spec_output("table", "T-1", label = "Demographics")
  expect_identical(.tpl_study_read1("output.label", output = o), "Demographics")
  expect_null(.tpl_study_read1("output.label", output = NULL))
  expect_null(.tpl_study_read1("output.page.missing", output = o))
})
