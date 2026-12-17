# A right report of every bundled template has nothing to put right in
# tfl_check_spec() (SR0009): an AI draft is sent back while the check finds an
# error or a warning.

test_that("a report of every bundled template, minimal and full, has no error and no warning", {
  skip_on_cran()
  d <- ep_study(withr::local_tempdir())
  st <- suppressMessages(tfl_read_study_spec(d))
  found <- character()
  # (one record a subject and parameter, as a real report picks them)
  one_visit <- list(t_shift = tfl_r('AVISIT == "WORST POST-BASELINE"'), t_listing_summary = tfl_r('AVISIT == "BASELINE"'))
  for (nm in names(ep_reports)) {
    f <- file.path(d, "spec", "outputs", paste0("X-", nm, ".yml"))
    o <- tfl_read_output(f)
    # (the template's own sample values, where it has them; the rest as the
    # test report has them)
    a <- tfl_arg_defs(template = paste0("tflspec_v1/", nm))
    o$template$args[a$name[lengths(a$sample) > 0L]] <- NULL
    if (nm %in% names(one_visit)) o$template$args$where <- one_visit[[nm]]
    full <- tfl_report_params(o, st, "full", sample = TRUE)
    for (form in c("minimal", "full")) {
      tfl_write_output(tfl_report_params(full, st, form), f)
      r <- suppressWarnings(suppressMessages(tfl_check_spec(st, output_id = o$id)))
      r <- r[r$level %in% c("error", "warning"), , drop = FALSE]
      found <- c(found, sprintf("%s (%s): %s: %s", nm, form, r$item, r$message))
    }
  }
  expect_identical(found, character())
})

test_that("a logical constant may be written as R, and a header's `span` a row at a time", {
  item <- function(fn, ...) tfl_schema_check(tfl_item(fn, list(...)))
  expect_identical(nrow(item("table_plan", cols = "TRT01A", rows = "variable", label = tfl_r("NA"))), 0L)
  expect_match(item("table_plan", cols = "TRT01A", rows = "variable", label = tfl_r("NB"))$message, "an !r expression")
  span <- list(list(.values = "one"), list(.values = "each"))
  expect_identical(nrow(item("plan_col_header", lines = list(list(.values = "Time"), list(.values = "{col}")), span = span)), 0L)
  expect_identical(item("plan_col_header", span = list("one"))$level, "error")
})
