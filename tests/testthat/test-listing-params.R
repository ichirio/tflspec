# A listing's type and rows a page as tflspec_listing params (tflspec#1051
# T1 step 2c): `type` (plan_listing's) beside `max_rows`.  The styles
# (standard_listing, small_letter) hold the page only.  Fictional data only.

lp_report <- function(...) {
  c("id: X-LP", "label: a fictional listing", "kind: listing", "template:",
    "  name: tflspec_v1/tflspec_listing",
    "  from: ADAE",
    "  columns:", "    - {vars: [USUBJID], label: Subject}",
    "    - {vars: [AEDECOD], label: Preferred term}", ...)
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

test_that("tflspec_listing defines max_rows, no type (one template a plan_listing type); its styles stay styles", {
  def <- tflspec:::.tpl_def("tflspec_v1/tflspec_listing")
  p <- def$params
  expect_null(p$type)
  expect_identical(p$max_rows$type, "number")
  expect_identical(attr(def, "style"), "small_letter")
  expect_false("type" %in% tfl_arg_defs(template = "tflspec_v1/tflspec_listing")$name)
})

test_that("a listing is multiline; a report's type is not an argument (owner 12-07)", {
  d <- lp_study()
  expect_match(lp_code(d, lp_report()), "plan_listing\\(\\s*type = \"multiline\"")
  expect_error(lp_code(d, lp_report("  type: wide")), "type")
})

test_that("a listing's rows a page: the report's, else series.yml's max_rows", {
  d <- lp_study()
  sv <- tfl_series_read("tflspec_v1", dir = file.path(d, "spec", "series"))$values
  expect_match(lp_code(d, lp_report()), sprintf("max_rows = %s", sv$max_rows), fixed = TRUE)
  expect_match(lp_code(d, lp_report("  max_rows: 17")), "max_rows = 17", fixed = TRUE)
})

# spec: SR0794 (3-12-10, the parameter table: population defaults to not filtered, canon 12-11)
test_that("tflspec_listing's population is none by default: adsl_sub is not filtered by a set", {
  d <- lp_study()
  expect_null(tflspec:::.tpl_def("tflspec_v1/tflspec_listing")$params$population$default)
  expect_identical(tflspec:::.tpl_def("tflspec_v1/tflspec_listing")$params$population$input, "pick")
  none <- lp_code(d, lp_report())
  expect_false(grepl("SAFFL", none, fixed = TRUE))
  # a given set filters adsl_sub
  some <- lp_code(d, lp_report("  population: SAF"))
  expect_match(some, "SAFFL", fixed = TRUE)
})
