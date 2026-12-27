# A report's tokens are its top-level `tokens:`; `tokens =` on the report
# functions is the same layer; {OUTPUT_SECTION} is an ordinary token
# (review doc 9.4; plan 15 and 16.2)

rt_dir <- function() system.file("extdata", "spec-yaml", package = "tflspec")
rt_copy <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  file.copy(list.files(rt_dir(), full.names = TRUE), d, recursive = TRUE)
  d
}
# the sample report with a title line that says {OUTPUT_SECTION}
rt_report <- function() {
  o <- tfl_read_outputs(rt_dir())[["T-14-1-1"]]
  o$page$titles[["3"]] <- list(center = "{OUTPUT_SECTION}")
  o
}

test_that("a report's tokens are its top-level tokens:, written before page:", {
  o <- tfl_read_outputs(rt_dir())[["T-14-1-1"]]
  expect_identical(o$tokens$OUTPUT_POPULATION, "Safety Analysis Set")
  expect_null(o$page$tokens)
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  txt <- readLines(f)
  expect_lt(grep("^tokens:", txt), grep("^page:", txt))
  expect_identical(tfl_read_output(f)$tokens, o$tokens)
  # the resolved report: the merged set in `$tokens`, none in `$page`
  s <- tfl_read_study_spec(rt_dir())
  r <- tfl_resolve_output(o, s)
  expect_null(r$page$tokens)
  expect_identical(r$tokens$OUTPUT_POPULATION, "Safety Analysis Set")
  expect_identical(r$tokens$COMPANY, "Sample Pharma")
})

test_that("page: tokens: stops as an old form, in a report and in a page set", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "page:", "  tokens: {A: b}"), f)
  e <- tryCatch(tfl_read_output(f), error = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_match(conditionMessage(e), "page: tokens")
  expect_match(conditionMessage(e), "top-level `tokens:`", fixed = TRUE)
  expect_true("report_page_tokens" %in% e$problems$form)
  # tfl_check_spec() gives the row
  d <- rt_copy()
  writeLines(c("id: T-1", "kind: table", "page:", "  tokens: {A: b}"),
             file.path(d, "outputs", "T-1.yml"))
  p <- tfl_check_spec(d, adam = FALSE)
  expect_true(any(p$output_id %in% "T-1" & grepl("page: tokens", p$item) & p$level == "error"))
  # a template holds no tokens: a `tokens:` key stops, `page: tokens:` is the old form
  expect_error(tflspec:::.tr_no_tokens(list(tokens = list(A = "b")), "s/t", "who"),
               "not a key of a template")
  expect_error(tflspec:::.tr_no_tokens(list(page = list(tokens = list(A = "b"))), "s/t", "who"),
               class = "tflspec_old_form")
  expect_error(tflspec:::.page_config_check(list(tokens = list(A = "b")), "a style"),
               class = "tflspec_old_form")
})

test_that("SR0347 {OUTPUT_SECTION} is an ordinary token: no value stops, tokens = gives it", {
  s <- tfl_read_study_spec(rt_dir())
  o <- rt_report()
  expect_false("OUTPUT_SECTION" %in% tflspec:::.ard_spec_output_tokens)
  expect_error(tfl_report_code(o, content = "plan", study = s), "{OUTPUT_SECTION} has no value",
               fixed = TRUE)
  expect_error(tfl_report_code(o, content = "plan", study = s), "tokens:", fixed = TRUE)
  code <- tfl_report_code(o, content = "plan", study = s, tokens = list(OUTPUT_SECTION = "Demographics"))
  expect_true(any(grepl("OUTPUT_SECTION = \"Demographics\"", code, fixed = TRUE)))
  # the report's own tokens: gives it too
  o2 <- o
  o2$tokens$OUTPUT_SECTION <- "Own"
  expect_true(any(grepl("OUTPUT_SECTION = \"Own\"", tfl_report_code(o2, content = "plan", study = s),
                        fixed = TRUE)))
  tk <- tfl_report_tokens(o, study = s, tokens = list(OUTPUT_SECTION = "Demographics"))
  expect_identical(tk[["OUTPUT_SECTION"]], "Demographics")
  expect_identical(tk[["OUTPUT_POPULATION"]], "Safety Analysis Set")
})

test_that("SR0344 the same name in the report's tokens: and tokens = stops, in the four functions", {
  s <- tfl_read_study_spec(rt_dir())
  o <- rt_report()
  o$tokens$OUTPUT_SECTION <- "A"
  tk <- list(OUTPUT_SECTION = "B")
  msg <- "OUTPUT_SECTION is in the report's tokens: and in tokens =; keep one"
  expect_error(tfl_report(o, content = "x", study = s, tokens = tk), msg, fixed = TRUE)
  expect_error(tfl_report_code(o, content = "plan", study = s, tokens = tk), msg, fixed = TRUE)
  expect_error(tfl_report_tokens(o, study = s, tokens = tk), msg, fixed = TRUE)
  expect_error(tfl_resolve_output(o, s, tokens = tk), "T-14-1-1", fixed = TRUE)
  # tfl_check_spec(): an error row of the report, for every report it checks
  d <- rt_copy()
  p <- tfl_check_spec(d, adam = FALSE, tokens = list(OUTPUT_POPULATION = "x"))
  r <- p[p$output_id %in% "T-14-1-1" & p$level == "error", ]
  expect_true(any(grepl("OUTPUT_POPULATION is in the report's tokens: and in tokens =", r$message,
                        fixed = TRUE)))
  # a name only in tokens = is no conflict, and the argument is a named list of text
  p2 <- tfl_check_spec(d, adam = FALSE, tokens = list(OUTPUT_SECTION = "x"))
  expect_false(any(grepl("tokens =", p2$message, fixed = TRUE)))
  expect_error(tfl_check_spec(d, adam = FALSE, tokens = list("x")), "named list of text")
  # a report of the sheets has no such layer
  expect_error(tfl_report_tokens(tfl_table_spec(report = data.frame(output_id = "T-1", type = "table")),
                                 "T-1", tokens = tk), "YAML report")
})

test_that("a report's rows of the tokens sheet are its top-level tokens:, both ways", {
  skip_if_not_installed("openxlsx")
  d <- rt_copy()
  f <- file.path(d, "view.xlsx")
  tfl_write_spec_xlsx(d, f)
  tk <- openxlsx::read.xlsx(f, "tokens")
  expect_true(any(tk$output_id %in% "T-14-1-1" & tk$name == "OUTPUT_POPULATION"))
  wb <- openxlsx::loadWorkbook(f)
  x <- openxlsx::read.xlsx(wb, "tokens")
  x[] <- lapply(x, as.character)
  x$value[x$output_id %in% "T-14-1-1" & x$name == "OUTPUT_POPULATION"] <- "Edited"
  openxlsx::removeWorksheet(wb, "tokens")
  openxlsx::addWorksheet(wb, "tokens")
  openxlsx::writeData(wb, "tokens", x, keepNA = FALSE)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  tflspec:::tfl_import_spec_xlsx(d, f)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  expect_identical(o$tokens$OUTPUT_POPULATION, "Edited")
  expect_null(o$page$tokens)
  sh <- tfl_sheets_from_yaml(d)
  expect_identical(sh$table$tokens$value[sh$table$tokens$output_id %in% "T-14-1-1" &
                                          sh$table$tokens$name == "OUTPUT_POPULATION"], "Edited")
})

test_that("SR0342 SR0451 tfl_report_program() takes tokens = as the report's own layer", {
  s <- tfl_read_study_spec(rt_dir())
  o <- rt_report()
  r <- list(id = "T-14-1-1", type = "table", program = "T-14-1-1.R", file = "T-14-1-1.rtf",
            output = o, spec_output = o)
  sh <- list()
  prog <- function(rr, ...) tfl_report_program(rr, study = s, shared = sh, date = as.Date("2026-01-01"),
                                              generator = "tflspec 0.0.0", ...)
  code <- prog(r, tokens = list(OUTPUT_SECTION = "Demographics"))
  expect_true(any(grepl("OUTPUT_SECTION = \"Demographics\"", code, fixed = TRUE)))
  # a name in both places stops
  r2 <- r
  r2$output$tokens$OUTPUT_SECTION <- "A"
  expect_error(prog(r2, tokens = list(OUTPUT_SECTION = "B")),
               "OUTPUT_SECTION is in the report's tokens: and in tokens =; keep one", fixed = TRUE)
  # a report with no YAML output (the sheets) has no such layer
  r3 <- r
  r3["output"] <- list(NULL)
  expect_error(prog(r3, tokens = list(OUTPUT_SECTION = "B")), "YAML report", fixed = TRUE)
})
