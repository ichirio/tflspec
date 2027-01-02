# The code templates and the setup code as part SPEC files (tflspec#1051 T1
# step 2b): code_templates.yml and setup_code.yml, read, written and checked
# by tflspec; a path given where the program makers take them.  Fictional
# data only.

code_file <- function(lines, env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = env)
  writeLines(lines, f, useBytes = TRUE)
  f
}

test_that("both part files round-trip to the built-in, exactly", {
  b <- tfl_builtin_standards()
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_code_templates(b$code_templates, f)
  expect_identical(tfl_read_code_templates(f), b$code_templates)
  expect_identical(readLines(f)[1:2], c("spec_version: 3", "code_templates:"))
  # (a code of several lines is a literal block, its lines as they are)
  expect_true(any(grepl("^    code: \\|-?$", readLines(f))))
  g <- withr::local_tempfile(fileext = ".yml")
  tfl_write_setup_code(b$setup_code, g)
  expect_identical(tfl_read_setup_code(g), b$setup_code)
})

test_that("a blank setup line survives the round trip, and indentation is kept", {
  x <- data.frame(code = c("f <- function(x) {", "  x + 1", "}", "", "options(warn = 1)"),
                  note = c("a helper", NA, NA, NA, NA), stringsAsFactors = FALSE)
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_setup_code(x, f)
  expect_true("  - code: ''" %in% readLines(f))
  expect_identical(tfl_read_setup_code(f), x)
  # (NA in the frame is a blank line too, read back as "")
  x2 <- x
  x2$code[4] <- NA
  tfl_write_setup_code(x2, f)
  expect_identical(tfl_read_setup_code(f), x)
})

test_that("a code_templates file is the whole part: one template gives that one and no other", {
  f <- code_file(c("spec_version: 3", "code_templates:",
                   "  - {name: table_process, code: 'data <- normalize_ard(ard, fictional = TRUE)'}"))
  t <- tfl_read_code_templates(f)
  expect_identical(t$name, "table_process")
  # (the program makers: the template given, the others none -- as the data frame)
  std <- function(x) list(code_templates = x)
  expect_identical(tflspec:::.rp_template(std(f), c("table_data", "table_process", "figure_plot")),
                   tflspec:::.rp_template(std(t), c("table_data", "table_process", "figure_plot")))
  got <- tflspec:::.rp_template(std(f), c("table_data", "table_process"))
  expect_true(is.na(got[[1L]]))
  expect_identical(got[[2L]], "data <- normalize_ard(ard, fictional = TRUE)")
})

test_that("each check of the reader stops, saying the row and what to write", {
  env <- environment()
  ct <- function(...) code_file(c("spec_version: 3", "code_templates:", ...), env)
  sc <- function(...) code_file(c("spec_version: 3", "setup_code:", ...), env)
  # the spec_version and the file's keys (one reader with the ARD parts)
  expect_error(tfl_read_code_templates(code_file(c("code_templates: []"), env)),
               "no `spec_version`: write `spec_version: 3`")
  expect_error(tfl_read_setup_code(code_file(c("spec_version: 3", "setup: []"), env)),
               "a key it does not take: `setup`")
  # a row's keys: a closed list, a typo named
  expect_error(tfl_read_code_templates(ct("  - {name: table_data, cod: x}")),
               "row 1: a key it does not take: `cod` \\(did you mean `code`\\?\\)")
  # a template's name: given, once, one of the built-in's
  expect_error(tfl_read_code_templates(ct("  - {code: x}")), "row\\(s\\) 1 give no `name`")
  expect_error(tfl_read_code_templates(ct("  - {name: table_data}", "  - {name: table_data, code: x}")),
               "row 2: name table_data appears twice")
  expect_error(tfl_read_code_templates(ct("  - {name: table_dat, code: x}")),
               "row 1: `name` table_dat is not a code template \\(did you mean table_data\\?\\)")
  # a copy of a series with the entry no program writes: it reads as before
  expect_identical(tfl_read_code_templates(ct("  - {name: setup, note: old}"))$name, "setup")
  # every setup row gives its code (a blank line is code: "")
  expect_error(tfl_read_setup_code(sc("  - {note: a line}")), "row 1 gives no `code`")
  # the code: parsed, never run; curly quotes stop
  expect_error(tfl_read_code_templates(ct("  - {name: table_data, code: 'x <- (1'}")),
               "row 1, `name` table_data: `code` does not read as R")
  expect_error(tfl_read_code_templates(ct("  - {name: table_data, code: 'stop(\u201cno\u201d)'}")),
               "row 1, `name` table_data: `code` has curly quotes .*R needs straight quotes")
  expect_error(tfl_read_setup_code(sc("  - {code: 'library(dplyr)'}", "  - {code: 'message(\u2018x\u2019)'}")),
               "row 2: `code` has curly quotes")
  # a template's tokens read as names; another {...} stays as it is
  expect_identical(nrow(tfl_read_code_templates(ct(
    "  - {name: table_data, code: 'ard <- readRDS(\"{ARD}\"); id <- {OUTPUT_ID}; s <- \"{NOT_A_TOKEN}\"'}"))), 1L)
  # the setup lines are read together, {STUDY_ID} a name; the error names the row
  expect_identical(nrow(tfl_read_setup_code(sc("  - {code: 'f <- function() {'}",
                                               "  - {code: '  {STUDY_ID}'}",
                                               "  - {code: '}'}"))), 3L)
  expect_error(tfl_read_setup_code(sc("  - {code: 'library(dplyr)'}", "  - {code: 'x <- )'}")),
               "row 2: `code` does not read as R")
  # (never run: a stop() reads)
  expect_identical(nrow(tfl_read_setup_code(sc("  - {code: 'stop(\"never\")'}"))), 1L)
})

test_that("the writer checks what it writes", {
  f <- withr::local_tempfile(fileext = ".yml")
  expect_error(tfl_write_code_templates(data.frame(name = "other", code = "x"), f),
               "is not a code template")
  expect_false(file.exists(f))
  expect_error(tfl_write_setup_code(data.frame(code = "x <- (", note = NA), f), "does not read as R")
  expect_error(tfl_write_setup_code(data.frame(code = "x", extra = 1), f),
               "columns the part does not take: `extra`")
})

test_that("a path where the makers take the code: the same programs as the data frame", {
  dir <- withr::local_tempdir()
  x <- fx_inputs(test_path("fixtures", "programs-family", "in", "sample-company.rds"))
  if (!is.null(x$study) && isTRUE(x$study_dir)) {
    x$study$dir <- test_path("fixtures", "programs-family", "study", "sample-company")
  }
  ct <- file.path(dir, "code_templates.yml")
  tfl_write_code_templates(x$standards$code_templates, ct)
  by_path <- x$standards
  by_path$code_templates <- ct
  prog <- function(std, id) tryCatch(tfl_report_program(
    x$reports[[id]], study = x$study, shared = x$shared, standards = std,
    attached = x$attached, study_code = x$study_code, layout = x$layout, date = x$date,
    generator = "test", todo = FALSE), error = function(e) conditionMessage(e))
  for (id in names(x$reports)) {
    expect_identical(prog(by_path, id), prog(x$standards, id), info = id)
  }
  # the setup code: the company's setup program
  sc <- file.path(dir, "setup_code.yml")
  setup <- data.frame(code = c("library(dplyr)", "", "study <- \"{STUDY_ID}\""),
                      note = c("fictional", NA, NA), stringsAsFactors = FALSE)
  tfl_write_setup_code(setup, sc)
  company <- function(s) tfl_setup_program("company_setup", meta = list(study_id = "FICT-1"),
                                           standards = list(setup_code = s),
                                           date = as.Date("2026-01-01"))
  expect_identical(company(sc), company(setup))
  expect_true("study <- \"FICT-1\"" %in% company(sc))
  # (anything else stops, saying what it takes)
  expect_error(company(1), "the setup code, a data frame or the path of its file")
})

test_that("a part file is read once while it is the same; changed, it is read again", {
  b <- tfl_builtin_standards()
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_setup_code(b$setup_code, f)
  n <- 0L
  read <- tflspec:::.spec_part_read_file
  local_mocked_bindings(.spec_part_read_file = function(...) {
    n <<- n + 1L
    read(...)
  })
  for (i in 1:3) expect_identical(tfl_read_setup_code(f), b$setup_code)
  expect_identical(n, 1L)
  x <- b$setup_code[1L, , drop = FALSE]
  tfl_write_setup_code(x, f)
  expect_identical(tfl_read_setup_code(f), x)
  expect_identical(n, 2L)
})

test_that("table_data: a report whose ARD was never made stops; an empty ARD (no record) goes on (SR1278)", {
  b <- tfl_builtin_standards()
  code <- b$code_templates$code[b$code_templates$name == "table_data"]
  d <- withr::local_tempdir()
  f <- file.path(normalizePath(d, "/"), "R-1.rds")
  run <- function() {
    src <- gsub("{ARD_PROGRAM}", "programs/ard/R-1.R", gsub("{ARD}", f, code, fixed = TRUE), fixed = TRUE)
    e <- new.env()
    e$report_id <- "R-1"
    eval(parse(text = src), e)
    e$ard
  }
  # (never made: the message of the report program, word for word)
  expect_error(run(), "The study ARD has no rows for R-1: run programs/ard/R-1.R first.", fixed = TRUE)
  # (made, with no record: the rows of the report, none)
  saveRDS(data.frame(output_id = character(), population_id = character(), variable = character(),
                     stat = I(list())), f)
  expect_identical(nrow(run()), 0L)
  expect_identical(names(run()), c("variable", "stat"))
  # (made: its rows)
  saveRDS(data.frame(output_id = c("R-1", "R-2"), population_id = "SAF", variable = c("A", "B")), f)
  expect_identical(run()$variable, "A")
})
