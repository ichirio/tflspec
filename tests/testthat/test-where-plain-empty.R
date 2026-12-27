# SR1534: a forgotten value, `{AESER: }`, is an error with the way to write it;
# an empty value anywhere else is read as it always was (none).

test_that("SR1534 the reader: an empty value in a condition's map is a mark, `~` and `null` are blank, an empty value elsewhere is none", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("a: {where: {AESER: }}", "b: {where: , titles: , x: ~, y: null}",
               "c: {where: [{AESER: Y}, {B: }]}", "d: {params: {where: {label: x, default: }}}",
               "e: {other: {A: }}", "f: {where: {A: [Y, ~], B: ~, C: null}}"), f)
  y <- tflspec:::.yaml_read_file(f, handlers = tflspec:::.yaml_handlers())
  expect_s3_class(y$a$where$AESER, "tfl_empty")
  expect_null(y$b$where)
  expect_null(y$b$titles)
  expect_s3_class(y$c$where[[2L]]$B, "tfl_empty")
  expect_null(y$d$params$where$default)
  expect_null(y$e$other$A)
  expect_identical(y$f$where, list(A = list("Y", NULL), B = NULL, C = NULL))
})

test_that("SR1534 a data row `where: {AESER: }` stops with the row and the way to write it; `~` is a blank", {
  skip_if_not_installed("haven")
  d <- as_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f)
  at <- grep("^  - id: adsl_sub$", y)[1L]
  writeLines(append(y, "    where: {SEX: }", after = at + 1L), f)
  code <- function() withr::with_dir(d, suppressMessages(tfl_ard_code(tfl_read_study_spec(d), output_id = "T-14-1-1", save = FALSE)))
  # (a report that cannot be read is left out with a warning that says why)
  e <- tryCatch(withCallingHandlers(code(), warning = function(w) stop(conditionMessage(w), call. = FALSE)),
                error = function(err) conditionMessage(err))
  expect_match(e, "data row adsl_sub, `where`: `SEX` has no value. Write `~` for a blank, or a value.", fixed = TRUE)
  writeLines(append(y, "    where: {SEX: ~}", after = at + 1L), f)
  expect_no_warning(code())
})
