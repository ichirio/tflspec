# A right report of every bundled template has nothing to put right in
# tfl_check_spec() (SR0009): an AI draft is sent back while the check finds an
# error or a warning.

test_that("a report of every bundled template, minimal and full, has no error and no warning", {
  skip_on_cran()
  d <- ep_study(withr::local_tempdir())
  # (the company's own COMPANY and STATUS: the series' sample values are a warning, SR1369)
  writeLines("tokens: {COMPANY: Acme Corp, STATUS: FINAL}", file.path(d, "spec", "options.yml"))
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
      tfl_write_output(ep_with_rows(tfl_report_params(full, st, form)), f)
      # (the SPEC alone: the template's sample values are not the test study's data's,
      # the check of a condition's values against the data has its own tests, SR1497)
      r <- suppressWarnings(suppressMessages(tfl_check_spec(st, output_id = o$id, adam = FALSE)))
      r <- r[r$level %in% c("error", "warning"), , drop = FALSE]
      found <- c(found, sprintf("%s (%s): %s: %s", nm, form, r$item, r$message))
      # (its resolved items one at a time, as the AI's draft is checked; #1324)
      ro <- tfl_resolve_output(tfl_read_output(f), st)
      items <- Filter(function(it) it$fn %in% names(tfl_schema()), .content_to_check(ro))
      r <- do.call(rbind, lapply(items, tfl_schema_check))
      found <- c(found, sprintf("%s (%s), items: %s(%s): %s", nm, form, r$fn, r$arg, r$message))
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

test_that("a check reads a code-list reference as its value, and runs no other R", {
  o <- tfl_output("T-1", "table", template = NULL, content = list(tfl_item("plan_labels", list(
    SEX = tfl_r("study$codelists$SEX"), RACE = tfl_r("c(RACE = \"Race\", study$codelists$SEX)"),
    AGE = tfl_r("{stop(\"run\"); study$codelists$SEX}")))))
  a <- .content_to_check(o, list(SEX = c(F = "Female")))[[1L]]$args
  expect_identical(a, list(SEX = c(F = "Female"), RACE = c(RACE = "Race", F = "Female")))
  # (a map all of whose entries are references that cannot be worked out is left out whole, not kept empty)
  n <- tfl_output("T-1", "table", template = NULL, content = list(tfl_item("plan_nest", list(
    DCSREAS = list(EOSSTT = tfl_r("local({ cl <- study$codelists$EOSSTT; cl[1] })"))))))
  expect_identical(.content_to_check(n, list(EOSSTT = c(A = "a")))[[1L]]$args, list(DCSREAS = list(EOSSTT = c(A = "a"))))
  # (a template's own group heading, read from the ARD once the table is made, is left out; another !r is the user's and stays)
  g <- tfl_output("T-1", "table", template = NULL, content = list(tfl_item("plan_labels", list(
    TRT01A = tfl_r("group_n_labels(ard, \"TRT01A\")"), SEX = tfl_r("sample(3)")))))
  expect_identical(names(.content_to_check(g, list(SEX = c(F = "Female")))[[1L]]$args), "SEX")
  # (a list where one text is due is refused, as the value it is)
  o$content <- list(tfl_item("plan_total", list(label = tfl_r("study$codelists$SEX"))))
  bad <- .content_to_check(o, list(SEX = c(F = "Female", M = "Male")))[[1L]]
  expect_identical(tfl_schema_check(bad)$level, "error")
})
