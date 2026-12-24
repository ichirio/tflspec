# An item that repeats over condition rows (`params:` and `conditions:`, as
# f_forest_hr's HR and t_event's EVT) is reviewed row by row, with each
# {param} filled from the row (.items_by_row()).  The rules against the
# data (A02 / A03 over each row) are tflplanner's.

# the review of the study of every template's report (ep_study())
.ir_review <- function() {
  sh <- tfl_sheets_from_yaml(ep_study(withr_tempdir()), templates = "expand")
  tfl_review_spec(ard = sh$ard)
}

test_that(".items_by_row() fills every field the rules read and leaves an item without params alone", {
  a <- data.frame(output_id = "T-1", analysis_id = c("X", "Y"),
                  params = c("sg | lvl", NA), by = c("{sg}", "ARM"),
                  where = c('{sg} == "{lvl}"', "AGE > 1"), stringsAsFactors = FALSE)
  cs <- data.frame(output_id = "T-1", analysis_id = "X", row = c("1", "2"),
                   sg = c("SEX", "RACE"), lvl = c("F", NA), stringsAsFactors = FALSE)
  x <- list(analyses = a, conditions = cs)
  b <- .items_by_row(x)
  expect_identical(b$analysis_id, c("X", "X", "Y"))
  expect_identical(b$by, c("SEX", "RACE", "ARM"))
  expect_identical(b$where, c('SEX == "F"', 'RACE == ""', "AGE > 1"))
  expect_identical(b$cond_row[3L], NA_character_)
  expect_match(b$cond_row[2L], "conditions row 2: sg RACE", fixed = TRUE)
})

# Every template's report, reviewed: no message shows a {param} left unfilled.
# A brace a message shows on purpose is listed here with its reason.
test_that("no review message of any shipped template's report has an unfilled {...}", {
  skip_if_not_installed("haven")
  r <- .ir_review()
  open <- r[grepl("[{][A-Za-z_.]+[}]", r$message), ]
  allowed <- list()  # (none: a cell format such as "{mean} ({sd})" is no template's default)
  for (k in seq_len(nrow(open))) {
    ok <- any(vapply(allowed, function(p) grepl(p, open$message[k], fixed = TRUE), NA))
    expect_true(ok, info = paste(open$output_id[k], open$rule[k], open$message[k]))
  }
  # (every shipped template that makes a report is in the study: the
  # style and page templates are no reports)
  shipped <- sub("[.]yml$", "", list.files(system.file("series", "tflspec_v1", "templates",
                                                      package = "tflspec")))
  expect_setequal(setdiff(shipped, names(ep_reports)), c("page_small", "page_standard",
                                                         "style_figure", "style_table"))
})
