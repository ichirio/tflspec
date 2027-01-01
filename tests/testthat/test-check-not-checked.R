# tfl_check_spec(adam = ): what a data check could not work out is said, one
# row a report, level "note" (R/check_spec_not_checked.R).  Three kinds: a
# condition the check cannot run, one that is plainly wrong (its own error
# stays), a break in the check's own code.  Fictional data.

nc_study <- function(where = NA_character_) {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- tflspec:::.ai_chr(tflspec::adsl)
  lb <- tflspec:::.ai_chr(tflspec::adlb)
  lb <- lb[lb$PARAMCD %in% "ALT", , drop = FALSE]
  lb$ANL01FL <- "Y"
  k <- which(lb$SAFFL %in% "Y" & lb$AVISIT %in% "CYCLE 2 DAY 1")[1L]
  rt <- lb[k, , drop = FALSE]
  rt$ANL01FL <- ""
  lb <- rbind(lb, rt)
  haven::write_xpt(sl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(lb, file.path(d, "adam", "adlb.xpt"))
  .test_study_init(d, adam = "adam", study_id = "NC-1")
  copy_series_templates(d, series = "tflspec_v1")
  dat <- list(id = "adlb_alt", from = "ADLB", population = "SAF")
  if (!is.na(where)) dat$where <- where
  o <- tfl_set_report_set(spec_output("table", "T-LB", label = "ALT by visit",
    ard = list(analysis_data = list(dat),
               analyses = list(list(id = "VALUE", method = "continuous", data = "adlb_alt",
                                    by = c("TRT01A", "PARAMCD", "AVISIT"), variables = "AVAL"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-LB.yml"))
  list(dir = d, adam = list(ADSL = sl, ADLB = lb))
}
nc_rows <- function(p) p[p$item %in% "not checked", , drop = FALSE]

test_that("a condition the check cannot run: one note a report, with the condition and the error's words", {
  s <- nc_study(where = "my_own_flag(ANL01FL)")
  p <- tfl_check_spec(s$dir, "T-LB", adam = s$adam)
  n <- nc_rows(p)
  expect_identical(nrow(n), 1L)
  expect_identical(c(n$output_id, n$part, n$level), c("T-LB", "ard", "note"))
  expect_match(n$message, "`my_own_flag(ANL01FL)`", fixed = TRUE)
  expect_match(n$message, "which the check does not know", fixed = TRUE)
  expect_match(n$message, "Preview the report to see whether it holds.", fixed = TRUE)
  expect_match(n$message, "^Not checked: ")
  # (the app's Check screen picks the row by its rule)
  f <- tfl_check_findings(s$dir, "T-LB", data = TRUE)
  expect_identical(f$rule[grepl("^Not checked: ", f$message)], "K42")
})

test_that("a condition of known functions is run (dplyr::between is one): nothing to say", {
  s <- nc_study(where = "dplyr::between(AVAL, 0, 1e9)")
  p <- tfl_check_spec(s$dir, "T-LB", adam = s$adam)
  expect_identical(nrow(nc_rows(p)), 0L)
  # (the check ran: the retest at a visit is found, as with no condition)
  expect_true(any(grepl("n counts records", p$message, fixed = TRUE)))
})

test_that("a column that is nowhere: said once, by the error row when there is one, else by the note", {
  s <- nc_study(where = "NOSUCHCOLUMN == 1")
  p <- tfl_check_spec(s$dir, "T-LB", adam = s$adam)
  m <- p[grepl("NOSUCHCOLUMN", p$message, fixed = TRUE), , drop = FALSE]
  expect_identical(nrow(m), 1L)
  # (an error row that names the column leaves no note beside it)
  if (identical(m$level, "error")) expect_identical(nrow(nc_rows(p)), 0L) else expect_identical(m$item, "not checked")
})

test_that("a condition that runs but gives no TRUE/FALSE for the records is said in the row", {
  s <- nc_study(where = "AVAL")
  n <- nc_rows(tfl_check_spec(s$dir, "T-LB", adam = s$adam))
  expect_identical(nrow(n), 1L)
  expect_match(n$message, "gives no TRUE/FALSE for the records", fixed = TRUE)
})

test_that("a condition the gate refuses is not evaluated by the runner", {
  trace <- file.path(normalizePath(withr::local_tempdir(), winslash = "/"), "trace.txt")
  s <- nc_study(where = sprintf("file.create(\"%s\")", trace))
  n <- nc_rows(tfl_check_spec(s$dir, "T-LB", adam = s$adam))
  expect_false(file.exists(trace))
  expect_match(n$message, "file.create", fixed = TRUE)
})

test_that("a break in a check's own code is a note of its own, the other checks go on", {
  s <- nc_study()
  testthat::local_mocked_bindings(.check_worst_rows = function(...) stop("boom in the check"), .package = "tflspec")
  p <- tfl_check_spec(s$dir, "T-LB", adam = s$adam)
  n <- p[grepl("An error in the check", p$message, fixed = TRUE), , drop = FALSE]
  expect_identical(nrow(n), 1L)
  expect_identical(n$level, "note")
  expect_match(n$message, "boom in the check", fixed = TRUE)
  expect_identical(n$item, "not checked")
  expect_match(n$message, "An error in the check of worst value (not a fault of the report): boom", fixed = TRUE)
  expect_identical(n$output_id, "T-LB")
  expect_true(any(grepl("n counts records", p$message, fixed = TRUE)))
})

test_that("the check's sentences are a fixed template and its values: the row's text is the template filled", {
  s <- .check_sentences
  expect_true(all(nzchar(s)))
  for (k in names(s)) expect_false(grepl("%d", s[[k]], fixed = TRUE), info = k)
  expect_false(anyDuplicated(names(s)) > 0L)
  # (a group with no record: one for each ending, and one more naming the value)
  expect_length(grep("^group_gone_", names(s)), 2L * length(unique(.group_gone_templates)))
  row <- .check_say(s[["K40"]], c("r1", "t_x", "f(x)"), rule = "K40", output_id = "T1", part = "template",
                    item = "data: r1: then", level = "warning")
  expect_identical(row$message, sprintf(s[["K40"]], "r1", "t_x", "f(x)"))
  f <- .check_run$fields[[.check_field_key(row)]]
  expect_identical(f$template, s[["K40"]])
  expect_identical(f$args, c("r1", "t_x", "f(x)"))
  expect_null(f$sheet)
})
