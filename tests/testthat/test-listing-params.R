# A listing's type and rows a page as tflspec_listing params (tflspec#1051
# T1 step 2c): `type` (plan_listing's) beside `max_rows`.  The styles
# (standard_listing, small_listing) hold the page only.  Fictional data only.

lp_report <- function(...) {
  c("id: X-LP", "label: a fictional listing", "kind: listing", "template:",
    "  name: tflspec_v1/tflspec_listing",
    "  data:", "    from: ADAE",
    "  content:", "    columns:", "      - {vars: [USUBJID], label: Subject}",
    "      - {vars: [AEDECOD], label: Preferred term}", ...)
}

# the content code of a report of tflspec_listing in a fictional study
lp_code <- function(d, lines) {
  f <- file.path(d, "spec", "outputs", "X-LP.yml")
  writeLines(lines, f)
  st <- tfl_read_study_spec(d)
  o <- suppressMessages(tfl_resolve_output(tfl_read_output(f), st))
  paste(suppressMessages(tfl_content_code(o, study = st)), collapse = "\n")
}

lp_study <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  d <- as_study(root)
  invisible(suppressMessages(copy_series_templates(d, "tflspec_v1/tflspec_listing")))
  d
}

test_that("tflspec_listing defines type and max_rows; its styles stay styles", {
  def <- tflspec:::.tpl_def("tflspec_v1/tflspec_listing")
  p <- def$params
  expect_identical(p$type$type, "enum[multiline|wide]")
  expect_identical(p$type$default, "multiline")
  expect_identical(p$max_rows$type, "number")
  from <- attr(def, "from")
  expect_identical(from$params[["type"]], "tflspec_listing")
  expect_identical(from$defaults[["type"]], "tflspec_listing")
  expect_identical(attr(def, "style"), "small_listing")
  expect_true(all(c("type", "max_rows") %in% tfl_arg_defs(template = "tflspec_v1/tflspec_listing")$name))
})

test_that("a listing's type: the report's, multiline by default; one not of the enum stops", {
  d <- lp_study()
  expect_match(lp_code(d, lp_report()), "plan_listing\\(\\s*type = \"multiline\"")
  expect_match(lp_code(d, lp_report("    type: wide")), "plan_listing\\(\\s*type = \"wide\"")
  expect_error(lp_code(d, lp_report("    type: compact")), "compact")
})

test_that("a listing's rows a page: the report's, else series.yml's max_rows", {
  d <- lp_study()
  sv <- tfl_series_read("tflspec_v1", dir = file.path(d, "spec", "series"))$values
  expect_match(lp_code(d, lp_report()), sprintf("max_rows = %s", sv$max_rows), fixed = TRUE)
  expect_match(lp_code(d, lp_report("    max_rows: 17")), "max_rows = 17", fixed = TRUE)
})
