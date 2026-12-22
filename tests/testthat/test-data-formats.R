# One table of dataset file formats (R/data_formats.R), one spec_version rule,
# and the step keys of a report (#1183)

test_that("every format of the table reads, names its columns and writes its code", {
  d <- data.frame(A = 1:2, B = c("x", "y"))
  dir <- tempfile("fmt")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  f_rds <- file.path(dir, "a.rds")
  saveRDS(d, f_rds)
  f_csv <- file.path(dir, "a.csv")
  utils::write.csv(d, f_csv, row.names = FALSE)
  f_rda <- file.path(dir, "a.rda")
  save(d, file = f_rda)
  for (f in c(f_rds, f_csv, f_rda)) {
    expect_equal(as.data.frame(tflspec:::.data_read(f)), d, ignore_attr = TRUE)
    expect_match(tflspec:::.data_code(f, "'x'"), "x", fixed = TRUE)
  }
  expect_equal(tflspec:::.data_cols(f_rds), c("A", "B"))
  expect_equal(tflspec:::.data_cols(f_csv), c("A", "B"))
  expect_null(tflspec:::.data_cols(f_rda))
  expect_error(tflspec:::.data_read(file.path(dir, "a.txt")), "No reader for .txt")
  expect_error(tflspec:::.data_code("a.txt", "'a.txt'"), "No reader for .txt")
})

test_that("the generated reader code per extension is as it was", {
  code <- function(ext) tflspec:::.data_code(paste0("a.", ext), "'a'")
  expect_identical(code("rds"), "readRDS('a')")
  expect_identical(code("xpt"), "haven::read_xpt('a')")
  expect_identical(code("sas7bdat"), "haven::read_sas('a')")
  expect_identical(code("csv"), "read_csv_data('a')")
  expect_identical(code("parquet"), "arrow::read_parquet('a')")
  expect_match(code("RDA"), "^local[(][{] e <- new.env[(][)]; load[(]'a'")
})

test_that("the AI tools read the table's formats but csv, in its order", {
  dir <- tempfile("fmt")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  d <- data.frame(A = 1)
  saveRDS(d, file.path(dir, "adsl.rds"))
  utils::write.csv(d, file.path(dir, "adsl.csv"), row.names = FALSE)
  utils::write.csv(d, file.path(dir, "adae.csv"), row.names = FALSE)
  writeLines("x", file.path(dir, "notes.txt"))
  got <- basename(tflspec:::.ai_adam_files(dir))
  expect_identical(got, "adsl.rds")
})

test_that("a part file and study.yml share the spec_version rule", {
  chk <- function(v) tflspec:::.spec_version_check(v)$state
  v <- tflspec:::.spec_version
  expect_identical(chk(NULL), "old")
  expect_identical(chk(v - 1L), "old")
  expect_identical(chk(v), "ok")
  expect_identical(chk(v + 1L), "new")
  expect_identical(chk("x"), "bad")
  expect_identical(chk(c(v, v)), "bad")
  expect_error(tflspec:::.spec_part_version("x", "f.yml"), "not a number")
  expect_error(tflspec:::.check_spec_version("x", "study.yml"), "not a number")
  expect_error(tflspec:::.spec_part_version(v + 1L, "f.yml"), "Update tflspec")
  expect_error(tflspec:::.check_spec_version(v + 1L, "study.yml"), "Update tflspec")
  expect_invisible(tflspec:::.spec_part_version(v, "f.yml"))
  expect_invisible(tflspec:::.check_spec_version(v, "study.yml"))
  # the old-forms text names the number from .spec_version
  f <- tflspec:::.old_forms()
  row <- f$instead[f$id == "spec_version"]
  expect_match(row, sprintf("spec_version: %d", v), fixed = TRUE)
})

test_that("a report's step keys are the keys marked step in .spec_keys", {
  expect_setequal(tflspec:::.cl_step_parts(),
                  c("data", "ard", "content", "template",
                    "plot", "plots", "figure", "compose"))
})

test_that("a CSV dataset keeps its text, in the session and in the written program (#1460)", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  # BOM, CRLF, a quoted cell with comma, quote and a Japanese word, blank cells, "NA" as a value
  txt <- paste0("﻿", paste(c(
    'USUBJID,SUBJID,SEX,AGE,WT,CTRY,N1,BIG,NOTE',
    'S-1,001,F,34,1.10,NA,1,123456789012345678,"a, ""b"" 日本"',
    'S-2,002,F,41,2.5,US,,2,',
    'S-3,003,F,-7,3,,3,3,x'), collapse = "\r\n"), "\r\n")
  writeBin(charToRaw(enc2utf8(txt)), f)
  a <- tflspec:::.data_read(f)
  # the written program: the helper as the generated code carries it, run on its own
  env <- new.env(parent = baseenv())
  eval(parse(text = tflspec:::.study_helper_blocks("read_csv_data")), env)
  b <- eval(parse(text = tflspec:::.data_code(f, tflspec:::.path_code(f))), env)
  expect_identical(a, b)
  expect_named(a, c("USUBJID", "SUBJID", "SEX", "AGE", "WT", "CTRY", "N1", "BIG", "NOTE"))
  expect_identical(a$SUBJID, c("001", "002", "003"))
  expect_identical(a$SEX, c("F", "F", "F"))
  expect_identical(a$WT, c("1.10", "2.5", "3"))
  expect_identical(a$CTRY, c("NA", "US", ""))
  expect_identical(a$AGE, c(34L, 41L, -7L))
  expect_identical(a$N1, c(1L, NA, 3L))
  expect_identical(a$BIG, c("123456789012345678", "2", "3"))
  expect_identical(a$NOTE[1L], "a, \"b\" 日本")
  expect_false(any(vapply(a, is.logical, NA)))
  # the program carries the helper it calls
  expect_true("read_csv_data" %in% tflspec:::.fig_helpers_carried(tflspec:::.data_code(f, "'a'")))
})
