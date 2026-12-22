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

# the study helper as a written program carries it, run on its own
csv_helper <- function() {
  env <- new.env(parent = baseenv())
  eval(parse(text = tflspec:::.study_helper_blocks("read_csv_data")), env)
  env$read_csv_data
}

test_that("a CSV dataset keeps its codes and numbers, in the session and in the written program (SR1371)", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  # BOM, CRLF, a quoted cell with comma, quote and a Japanese word, blank cells
  txt <- paste0("\ufeff", paste(c(
    'USUBJID,SUBJID,SEX,AGE,WT,N1,BIG,AVAL,PCHG,HT,LONG,NOTE',
    'S-1,001,F,34,1.10,1,123456789012345678,1.25,1e-05,170.50,0.3333333333333333,"a, ""b"" \u65e5\u672c"',
    'S-2,002,F,41,2.5,,2,NA,-3.5,165.00,0.5,',
    'S-3,003,F,-7,3,3,3,100000,12,,1,x'), collapse = "\r\n"), "\r\n")
  writeBin(charToRaw(enc2utf8(txt)), f)
  a <- tflspec:::.data_read(f)
  b <- eval(parse(text = tflspec:::.data_code(f, tflspec:::.path_code(f))), list(read_csv_data = csv_helper()))
  expect_identical(a, b)
  expect_named(a, c("USUBJID", "SUBJID", "SEX", "AGE", "WT", "N1", "BIG", "AVAL", "PCHG", "HT", "LONG", "NOTE"))
  # codes stay text: a leading zero, and a whole number of more than 15 digits
  expect_identical(a$SUBJID, c("001", "002", "003"))
  expect_identical(a$BIG, c("123456789012345678", "2", "3"))
  # T / F stay text; nothing is a logical
  expect_identical(a$SEX, c("F", "F", "F"))
  expect_false(any(vapply(a, is.logical, NA)))
  # numbers stay numbers: trailing zeros, a signed exponent, R's own forms, a missing cell
  expect_identical(a$AGE, c(34L, 41L, -7L))
  expect_identical(a$WT, c(1.1, 2.5, 3))
  expect_identical(a$N1, c(1L, NA, 3L))
  expect_identical(a$AVAL, c(1.25, NA, 100000))
  expect_identical(a$PCHG, c(1e-05, -3.5, 12))
  expect_identical(a$HT, c(170.5, 165, NA))
  expect_identical(a$LONG, c(0.3333333333333333, 0.5, 1))
  expect_identical(a$NOTE, c("a, \"b\" \u65e5\u672c", "", "x"))
  # the program carries the helper it calls
  expect_true("read_csv_data" %in% tflspec:::.fig_helpers_carried(tflspec:::.data_code(f, "'a'")))
})

test_that("a CSV column with an exponent without a sign, or one code, stays text (SR1371)", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("A,B,C", "1E5,1,2", "2E3,2,x", "3E1,3,4"), f)
  a <- csv_helper()(f)
  expect_identical(a$A, c("1E5", "2E3", "3E1"))
  expect_identical(a$B, 1:3)
  expect_identical(a$C, c("2", "x", "4"))
})

test_that("a CSV number column with a sign, spaces or 1e-05 is numbers; an empty column is logical NA, as read.csv() gives (SR1371)", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("A,B,C,D", "-1.5, 2 ,1e-05,", "3,-4,2.5e+03,", " 7 ,5,-1e-05,"), f)
  a <- csv_helper()(f)
  expect_identical(a$A, c(-1.5, 3, 7))
  expect_identical(a$B, c(2L, -4L, 5L))
  expect_identical(a$C, c(1e-05, 2500, -1e-05))
  # all empty: logical NA, the same type read.csv() gives today
  expect_identical(a$D, rep(NA, 3L))
  expect_identical(class(a$D), class(utils::read.csv(f)$D))
})

test_that("NA in quotes is the text NA, NA without quotes is missing (SR1372)", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c("ID,CTRY,X", "1,\"NA\",NA", "2,JP,\"NA\"", "3,NA,", "4,\"a,\"\"NA\"\",b\",5"), f)
  a <- csv_helper()(f)
  expect_identical(a$CTRY, c("NA", "JP", NA, "a,\"NA\",b"))
  expect_identical(a$X, c(NA, "NA", "", "5"))
  # a file that quotes nothing: NA beside other two- or three-letter codes may be a code: a warning names the column; a number column never warns
  writeLines(c("ID,CTRY,SEX", "1,NA,M", "2,JP,F", "3,US,M"), f)
  expect_warning(a <- csv_helper()(f), "column CTRY")
  expect_identical(a$CTRY, c(NA, "JP", "US"))
  expect_identical(a$SEX, c("M", "F", "M"))
  writeLines(c("ID,N", "1,NA", "2,5"), f)
  expect_no_warning(csv_helper()(f))
})

test_that("a CSV written by write.csv() reads back as read.csv() reads it, but for the codes it would damage (SR1371)", {
  skip_if_not_installed("pharmaverseadam")
  read <- csv_helper()
  differs <- character()
  sets <- c(list(tfl_example_adam(n = 20)[c("ADSL", "ADAE", "ADLB", "ADTTE")]),
            list(list(ADSL = adsl, ADAE = adae, ADLB = adlb, ADTTE = adtte)),
            list(list(ADSL = pharmaverseadam::adsl, ADAE = pharmaverseadam::adae,
                      ADLB = pharmaverseadam::adlb, ADTTE = pharmaverseadam::adtte)))
  for (k in seq_along(sets)) for (nm in names(sets[[k]])) {
    d <- as.data.frame(sets[[k]][[nm]])
    d[] <- lapply(d, function(x) { attributes(x) <- attributes(x)[intersect(names(attributes(x)), c("class", "levels"))]; x })
    f <- tempfile(fileext = ".csv")
    utils::write.csv(d, f, row.names = FALSE)
    a <- suppressWarnings(read(f))
    b <- utils::read.csv(f)
    for (cn in names(b)) {
      same <- identical(a[[cn]], b[[cn]]) || (is.numeric(a[[cn]]) && is.numeric(b[[cn]]) && isTRUE(all.equal(a[[cn]], b[[cn]], tolerance = 0)))
      if (!same) differs <- c(differs, sprintf("%d %s %s: %s, was %s", k, nm, cn, class(a[[cn]])[1L], class(b[[cn]])[1L]))
    }
    unlink(f)
  }
  # the columns that differ are text where read.csv() read a logical or a number that is a code
  expect_snapshot(print(differs))
})
